%% Copyright (c) Loïc Hoguin <essen@ninenines.eu>
%%
%% Permission to use, copy, modify, and/or distribute this software for any
%% purpose with or without fee is hereby granted, provided that the above
%% copyright notice and this permission notice appear in all copies.
%%
%% THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
%% WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
%% MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
%% ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
%% WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
%% ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
%% OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.

-module(cowboy_http2).

-export([init/6]).
-export([init/10]).
-export([init/12]).
-export([loop/2]).

-export([system_continue/3]).
-export([system_terminate/4]).
-export([system_code_change/4]).

-type opts() :: #{
	active_n => pos_integer(),
	alpn_default_protocol => http | http2,
	compress_buffering => boolean(),
	compress_threshold => non_neg_integer(),
	connection_type => worker | supervisor,
	connection_window_margin_size => 0..16#7fffffff,
	connection_window_update_threshold => 0..16#7fffffff,
	dynamic_buffer => false | {pos_integer(), pos_integer()},
	dynamic_buffer_initial_average => non_neg_integer(),
	dynamic_buffer_initial_size => pos_integer(),
	enable_connect_protocol => boolean(),
	env => cowboy_middleware:env(),
	goaway_initial_timeout => timeout(),
	goaway_complete_timeout => timeout(),
	hibernate => boolean(),
	idle_timeout => timeout(),
	inactivity_timeout => timeout(),
	initial_connection_window_size => 65535..16#7fffffff,
	initial_stream_window_size => 0..16#7fffffff,
	linger_timeout => timeout(),
	logger => module(),
	max_authority_length => non_neg_integer(),
	max_cancel_stream_rate => {pos_integer(), timeout()},
	max_concurrent_streams => 0..16#ffffffff | infinity,
	max_connection_buffer_size => non_neg_integer(),
	max_connection_window_size => 0..16#7fffffff,
	max_decode_table_size => 0..16#ffffffff,
	max_encode_table_size => 0..16#ffffffff,
	max_fragmented_header_block_size => 16384..16#7fffffff,
	max_frame_size_received => 16384..16777215,
	max_frame_size_sent => 16384..16777215 | infinity,
	max_header_list_size => 0..16#ffffffff | infinity,
	max_headers => non_neg_integer(),
	max_received_frame_rate => {pos_integer(), timeout()},
	max_reset_stream_rate => {pos_integer(), timeout()},
	max_stream_buffer_size => non_neg_integer(),
	max_stream_window_size => 0..16#7fffffff,
	metrics_callback => cowboy_metrics_h:metrics_callback(),
	metrics_req_filter => fun((cowboy_req:req()) -> map()),
	metrics_resp_headers_filter => fun((cowboy:http_headers()) -> cowboy:http_headers()),
	middlewares => [module()],
	preface_timeout => timeout(),
	protocols => [http | http2],
	proxy_header => boolean(),
	reset_idle_timeout_on_send => boolean(),
	sendfile => boolean(),
	settings_timeout => timeout(),
	shutdown_timeout => timeout(),
	stream_handlers => [module()],
	stream_window_data_threshold => 0..16#7fffffff,
	stream_window_margin_size => 0..16#7fffffff,
	stream_window_update_threshold => 0..16#7fffffff,
	tracer_callback => cowboy_tracer_h:tracer_callback(),
	tracer_flags => [atom()],
	tracer_match_specs => cowboy_tracer_h:tracer_match_specs(),
	%% Open ended because configured stream handlers might add options.
	_ => _
}.
-export_type([opts/0]).

%% Relay data_delivery state for one stream.
%%
%% left starts at n and counts down on each relayed DATA
%% frame. 0 means need_ack was sent. acked means that
%% acknowledgement arrived while reading was disabled.
%%
%% out stays open while both local send buffers are under
%% their max. {blocked, Ref} means an alarm has gone on, or
%% relaying started with a buffer already full. Ref is the
%% send that is waiting, if any.
-record(relay, {
	flow :: non_neg_integer(),
	pid :: pid(),
	n :: pos_integer(),
	left :: non_neg_integer() | acked,
	out :: open | {blocked, undefined | reference()}
}).

-record(stream, {
	%% Request method.
	method :: binary(),

	%% Whether the stream is currently in a special state.
	%%
	%% - The running state is the normal state of a stream.
	%% - The relaying state is used by extended CONNECT protocols to
	%%   use a 'relay' data_delivery method.
	%% - The stopping state indicates the stream used the 'stop' command.
	status = running :: running | {relaying, #relay{}} | stopping,

	%% Flow requested for this stream.
	flow = 0 :: non_neg_integer(),

	%% Stream state.
	state :: {module, any()}
}).

%% We don't want to reset the idle timeout too often,
%% so we don't reset it on data. Instead we reset the
%% number of ticks we have observed. We divide the
%% timeout value by a value and that value becomes
%% the number of ticks at which point we can drop
%% the connection. This value is the number of ticks.
-define(IDLE_TIMEOUT_TICKS, 10).

%% How many file bytes to batch to send them more efficiently.
-define(FILE_COALESCE_LIMIT, 65536).

-record(state, {
	parent = undefined :: pid(),
	ref :: ranch:ref(),
	socket = undefined :: inet:socket(),
	transport :: module(),
	proxy_header :: undefined | ranch_proxy_header:proxy_info(),
	opts = #{} :: opts(),

	%% Timer for idle_timeout; also used for goaway timers.
	timer = undefined :: undefined | reference(),
	idle_timeout_num = 0 :: 0..?IDLE_TIMEOUT_TICKS,

	%% Remote address and port for the connection.
	peer = undefined :: {inet:ip_address(), inet:port_number()},

	%% Local address and port for the connection.
	sock = undefined :: {inet:ip_address(), inet:port_number()},

	%% Client certificate (TLS only).
	cert :: undefined | binary(),

	%% HTTP/2 state machine.
	http2_status :: sequence | settings | upgrade | connected | closing_initiated | closing,
	http2_machine :: cow_http2_machine:http2_machine(),

	%% HTTP/2 frame rate flood protection.
	frame_rate_num :: undefined | pos_integer(),
	frame_rate_time :: undefined | integer(),

	%% HTTP/2 reset stream flood protection.
	reset_rate_num :: undefined | pos_integer(),
	reset_rate_time :: undefined | integer(),

	%% HTTP/2 rapid reset attack protection.
	cancel_rate_num :: undefined | pos_integer(),
	cancel_rate_time :: undefined | integer(),

	%% Flow requested for all streams.
	flow = 0 :: non_neg_integer(),

	%% Dynamic buffer moving average and current buffer size.
	dynamic_buffer_size :: pos_integer() | false,
	dynamic_buffer_moving_average :: float(),

	%% Currently active HTTP/2 streams. Streams may be initiated either
	%% by the client or by the server through PUSH_PROMISE frames.
	streams = #{} :: #{cow_http2:streamid() => #stream{}},

	%% Streams can spawn zero or more children which are then managed
	%% by this module if operating as a supervisor.
	children = cowboy_children:init() :: cowboy_children:children()
}).

-spec init(pid(), ranch:ref(), inet:socket(), module(),
	ranch_proxy_header:proxy_info() | undefined, cowboy:opts()) -> no_return().

init(Parent, Ref, Socket, Transport, ProxyHeader, Opts) ->
	proc_lib:set_label({?MODULE, Ref}),
	{ok, Peer} = maybe_socket_error(undefined, Transport:peername(Socket),
		'A socket error occurred when retrieving the peer name.'),
	{ok, Sock} = maybe_socket_error(undefined, Transport:sockname(Socket),
		'A socket error occurred when retrieving the sock name.'),
	CertResult = case Transport:name() of
		ssl ->
			case ssl:peercert(Socket) of
				{error, no_peercert} ->
					{ok, undefined};
				Cert0 ->
					Cert0
			end;
		_ ->
			{ok, undefined}
	end,
	{ok, Cert} = maybe_socket_error(undefined, CertResult,
		'A socket error occurred when retrieving the client TLS certificate.'),
	init(Parent, Ref, Socket, Transport, ProxyHeader, Opts, Peer, Sock, Cert, <<>>).

-spec init(pid(), ranch:ref(), inet:socket(), module(),
	ranch_proxy_header:proxy_info() | undefined, cowboy:opts(),
	{inet:ip_address(), inet:port_number()}, {inet:ip_address(), inet:port_number()},
	binary() | undefined, binary()) -> no_return().

init(Parent, Ref, Socket, Transport, ProxyHeader, Opts, Peer, Sock, Cert, Buffer) ->
	proc_lib:set_label({?MODULE, Ref}),
	DynamicBuffer = init_dynamic_buffer_size(Opts),
	{ok, Preface, HTTP2Machine} = cow_http2_machine:init(server, Opts),
	%% Send the preface before doing all the init in case we get a socket error.
	ok = maybe_socket_error(undefined, Transport:send(Socket, Preface)),
	State = set_idle_timeout(init_rate_limiting(#state{parent=Parent, ref=Ref, socket=Socket,
		transport=Transport, proxy_header=ProxyHeader,
		opts=Opts, peer=Peer, sock=Sock, cert=Cert,
		dynamic_buffer_size=DynamicBuffer,
		dynamic_buffer_moving_average=maps:get(dynamic_buffer_initial_average, Opts, 0.0),
		http2_status=sequence, http2_machine=HTTP2Machine}), 0),
	safe_setopts_active(State),
	case Buffer of
		<<>> -> before_loop(State, Buffer);
		_ -> parse(State, Buffer)
	end.

init_rate_limiting(State0) ->
	CurrentTime = erlang:monotonic_time(millisecond),
	State1 = init_frame_rate_limiting(State0, CurrentTime),
	State2 = init_reset_rate_limiting(State1, CurrentTime),
	init_cancel_rate_limiting(State2, CurrentTime).

init_frame_rate_limiting(State=#state{opts=Opts}, CurrentTime) ->
	{FrameRateNum, FrameRatePeriod} = maps:get(max_received_frame_rate, Opts, {10000, 10000}),
	State#state{
		frame_rate_num=FrameRateNum, frame_rate_time=add_period(CurrentTime, FrameRatePeriod)
	}.

init_reset_rate_limiting(State=#state{opts=Opts}, CurrentTime) ->
	{ResetRateNum, ResetRatePeriod} = maps:get(max_reset_stream_rate, Opts, {10, 10000}),
	State#state{
		reset_rate_num=ResetRateNum, reset_rate_time=add_period(CurrentTime, ResetRatePeriod)
	}.

init_cancel_rate_limiting(State=#state{opts=Opts}, CurrentTime) ->
	{CancelRateNum, CancelRatePeriod} = maps:get(max_cancel_stream_rate, Opts, {500, 10000}),
	State#state{
		cancel_rate_num=CancelRateNum, cancel_rate_time=add_period(CurrentTime, CancelRatePeriod)
	}.

add_period(_, infinity) -> infinity;
add_period(Time, Period) -> Time + Period.

-spec init(pid(), ranch:ref(), inet:socket(), module(),
	ranch_proxy_header:proxy_info() | undefined, cowboy:opts(),
	{inet:ip_address(), inet:port_number()}, {inet:ip_address(), inet:port_number()},
	binary() | undefined, binary(), map() | undefined, cowboy_req:req()) -> no_return().

init(Parent, Ref, Socket, Transport, ProxyHeader, Opts, Peer, Sock, Cert, Buffer,
		_Settings, Req=#{method := Method}) ->
	proc_lib:set_label({?MODULE, Ref}),
	DynamicBuffer = init_dynamic_buffer_size(Opts),
	{ok, Preface, HTTP2Machine0} = cow_http2_machine:init(server, Opts),
	{ok, StreamID, HTTP2Machine}
		= cow_http2_machine:init_upgrade_stream(Method, HTTP2Machine0),
	State0 = #state{parent=Parent, ref=Ref, socket=Socket,
		transport=Transport, proxy_header=ProxyHeader,
		opts=Opts, peer=Peer, sock=Sock, cert=Cert,
		dynamic_buffer_size=DynamicBuffer,
		dynamic_buffer_moving_average=maps:get(dynamic_buffer_initial_average, Opts, 0.0),
		http2_status=upgrade, http2_machine=HTTP2Machine},
	State1 = headers_frame(State0#state{
		http2_machine=HTTP2Machine}, StreamID, Req),
	%% We assume that the upgrade will be applied. A stream handler
	%% must not prevent the normal operations of the server.
	State2 = info(State1, 1, {switch_protocol, #{
		<<"connection">> => <<"Upgrade">>,
		<<"upgrade">> => <<"h2c">>
	}, ?MODULE, undefined}), %% @todo undefined or #{}?
	State = set_idle_timeout(init_rate_limiting(State2#state{http2_status=sequence}), 0),
	%% In the case of HTTP/1.1 Upgrade we cannot send the Preface
	%% until we send the 101 response.
	ok = maybe_socket_error(State, Transport:send(Socket, Preface)),
	safe_setopts_active(State),
	case Buffer of
		<<>> -> before_loop(State, Buffer);
		_ -> parse(State, Buffer)
	end.

-include("cowboy_dynamic_buffer.hrl").

%% Because HTTP/2 has flow control and Cowboy has other rate limiting
%% mechanisms implemented, a very large active_n value should be fine,
%% as long as the stream handlers do their work in a timely manner.
%% However large active_n values reduce the impact of dynamic_buffer.
setopts_active(#state{socket=Socket, transport=Transport, opts=Opts}) ->
	N = maps:get(active_n, Opts, 1),
	Transport:setopts(Socket, [{active, N}]).

safe_setopts_active(State) ->
	ok = maybe_socket_error(State, setopts_active(State)).

before_loop(State=#state{opts=#{hibernate := true}}, Buffer) ->
	proc_lib:hibernate(?MODULE, loop, [State, Buffer]);
before_loop(State, Buffer) ->
	loop(State, Buffer).

-spec loop(#state{}, binary()) -> no_return().

loop(State=#state{parent=Parent, socket=Socket, transport=Transport,
		opts=Opts, timer=TimerRef, children=Children}, Buffer) ->
	Messages = Transport:messages(),
	InactivityTimeout = maps:get(inactivity_timeout, Opts, 300000),
	receive
		%% Socket messages.
		{OK, Socket, Data} when OK =:= element(1, Messages) ->
			State1 = #state{streams=Streams} = maybe_resize_buffer(State, Data),
			%% Frames received while no request is in progress must
			%% not postpone the idle timeout. Creating a stream resets it.
			State2 = case Streams =:= #{} of
				true -> State1;
				false -> State1#state{idle_timeout_num=0}
			end,
			parse(State2, << Buffer/binary, Data/binary >>);
		{Closed, Socket} when Closed =:= element(2, Messages) ->
			Reason = case State#state.http2_status of
				closing -> {stop, closed, 'The client is going away.'};
				_ -> {socket_error, closed, 'The socket has been closed.'}
			end,
			terminate(State, Reason);
		{Error, Socket, Reason} when Error =:= element(3, Messages) ->
			terminate(State, {socket_error, Reason, 'An error has occurred on the socket.'});
		{Passive, Socket} when Passive =:= element(4, Messages);
				%% Hardcoded for compatibility with Ranch 1.x.
				Passive =:= tcp_passive; Passive =:= ssl_passive ->
			safe_setopts_active(State),
			before_loop(State, Buffer);
		%% System messages.
		{'EXIT', Parent, shutdown} ->
			Reason = {stop, {exit, shutdown}, 'Parent process requested shutdown.'},
			before_loop(initiate_closing(State, Reason), Buffer);
		{'EXIT', Parent, Reason} ->
			terminate(State, {stop, {exit, Reason}, 'Parent process terminated.'});
		{system, From, Request} ->
			sys:handle_system_msg(Request, From, Parent, ?MODULE, [], {State, Buffer});
		%% Timeouts.
		{timeout, TimerRef, idle_timeout} ->
			tick_idle_timeout(State, Buffer);
		{timeout, Ref, {shutdown, Pid}} ->
			cowboy_children:shutdown_timeout(Children, Ref, Pid),
			before_loop(State, Buffer);
		{timeout, TRef, {cow_http2_machine, Name}} ->
			before_loop(timeout(State, Name, TRef), Buffer);
		{timeout, TimerRef, {goaway_initial_timeout, Reason}} ->
			before_loop(closing(State, Reason), Buffer);
		{timeout, TimerRef, {goaway_complete_timeout, Reason}} ->
			terminate(State, {stop, stop_reason(Reason),
				'Graceful shutdown timed out.'});
		%% Messages pertaining to a stream.
		{{Pid, StreamID}, Msg} when Pid =:= self() ->
			before_loop(info(State, StreamID, Msg), Buffer);
		{'$cowboy_relay_command', {Pid, StreamID}, RelayCommand} when Pid =:= self() ->
			before_loop(relay_command(State, StreamID, RelayCommand), Buffer);
		%% Exit signal from children.
		Msg = {'EXIT', Pid, _} ->
			before_loop(down(State, Pid, Msg), Buffer);
		%% Calls from supervisor module.
		{'$gen_call', From, Call} ->
			cowboy_children:handle_supervisor_call(Call, From, Children, ?MODULE),
			before_loop(State, Buffer);
		Msg ->
			cowboy:log(warning, "Received stray message ~p.", [Msg], Opts),
			before_loop(State, Buffer)
	after InactivityTimeout ->
		terminate(State, {internal_error, timeout, 'No message or data received before timeout.'})
	end.

tick_idle_timeout(State=#state{idle_timeout_num=?IDLE_TIMEOUT_TICKS}, _) ->
	terminate(State, {stop, timeout,
		'Connection idle longer than configuration allows.'});
tick_idle_timeout(State=#state{idle_timeout_num=TimeoutNum}, Buffer) ->
	before_loop(set_idle_timeout(State, TimeoutNum + 1), Buffer).

set_idle_timeout(State=#state{http2_status=Status, timer=TimerRef}, _)
		when Status =:= closing_initiated orelse Status =:= closing,
			TimerRef =/= undefined ->
	State;
set_idle_timeout(State=#state{opts=Opts}, TimeoutNum) ->
	case maps:get(idle_timeout, Opts, 60000) of
		infinity ->
			State#state{timer=undefined};
		Timeout ->
			set_timeout(State#state{idle_timeout_num=TimeoutNum},
				Timeout div ?IDLE_TIMEOUT_TICKS, idle_timeout)
	end.

set_timeout(State=#state{timer=TimerRef0}, Timeout, Message) ->
	ok = case TimerRef0 of
		undefined -> ok;
		_ -> erlang:cancel_timer(TimerRef0, [{async, true}, {info, false}])
	end,
	TimerRef = case Timeout of
		infinity -> undefined;
		Timeout -> erlang:start_timer(Timeout, self(), Message)
	end,
	State#state{timer=TimerRef}.

maybe_reset_idle_timeout(State=#state{opts=Opts}) ->
	case maps:get(reset_idle_timeout_on_send, Opts, false) of
		true ->
			State#state{idle_timeout_num=0};
		false ->
			State
	end.

%% HTTP/2 protocol parsing.

parse(State=#state{http2_status=sequence}, Data) ->
	case cow_http2:parse_sequence(Data) of
		{ok, Rest} ->
			parse(State#state{http2_status=settings}, Rest);
		more ->
			before_loop(State, Data);
		Error = {connection_error, _, _} ->
			terminate(State, Error)
	end;
parse(State=#state{http2_status=Status, http2_machine=HTTP2Machine, streams=Streams}, Data) ->
	MaxFrameSize = cow_http2_machine:get_local_setting(max_frame_size, HTTP2Machine),
	case cow_http2:parse(Data, MaxFrameSize) of
		{ok, Frame, Rest} ->
			parse(frame_rate(State, Frame), Rest);
		{ignore, Rest} ->
			parse(frame_rate(State, ignore), Rest);
		{stream_error, StreamID, Reason, Human, Rest} ->
			parse(reset_stream(State, StreamID, {stream_error, Reason, Human}), Rest);
		Error = {connection_error, _, _} ->
			terminate(State, Error);
		%% Terminate the connection if we are closing and all streams have completed.
		more when Status =:= closing, Streams =:= #{} ->
			terminate(State, {stop, normal, 'The connection is going away.'});
		more ->
			before_loop(State, Data)
	end.

%% Frame rate flood protection.

frame_rate(State0=#state{frame_rate_num=Num0, frame_rate_time=Time}, Frame) ->
	{Result, State} = case Num0 - 1 of
		0 ->
			CurrentTime = erlang:monotonic_time(millisecond),
			if
				CurrentTime < Time ->
					{error, State0};
				true ->
					%% When the option has a period of infinity we cannot reach this clause.
					{ok, init_frame_rate_limiting(State0, CurrentTime)}
			end;
		Num ->
			{ok, State0#state{frame_rate_num=Num}}
	end,
	case {Result, Frame} of
		{ok, ignore} -> ignored_frame(State);
		{ok, _} -> frame(State, Frame);
		{error, _} -> terminate(State, {connection_error, enhance_your_calm,
			'Frame rate larger than configuration allows. Flood? (CVE-2019-9512, CVE-2019-9515, CVE-2019-9518)'})
	end.

%% Frames received.

frame(State=#state{http2_machine=HTTP2Machine0}, Frame) ->
	case cow_http2_machine:frame(Frame, HTTP2Machine0) of
		{ok, HTTP2Machine} ->
			maybe_ack(State#state{http2_machine=HTTP2Machine}, Frame);
		{window_changed, Increment, HTTP2Machine} ->
			State1 = maybe_ack(State#state{http2_machine=HTTP2Machine}, Frame),
			window_changed(State1, Increment);
		{ok, {data, StreamID, IsFin, Data}, HTTP2Machine} ->
			data_frame(State#state{http2_machine=HTTP2Machine}, StreamID, IsFin, Data);
		{ok, {headers, StreamID, IsFin, Headers, PseudoHeaders, BodyLen}, HTTP2Machine} ->
			headers_frame(State#state{http2_machine=HTTP2Machine},
				StreamID, IsFin, Headers, PseudoHeaders, BodyLen);
		{ok, {trailers, _StreamID, _Trailers}, HTTP2Machine} ->
			%% @todo Propagate trailers.
			State#state{http2_machine=HTTP2Machine};
		{ok, {rst_stream, StreamID, Reason}, HTTP2Machine} ->
			%% The machine already dropped this stream's queued DATA.
			ConnBefore = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine0),
			State1 = rst_stream_frame(State#state{http2_machine=HTTP2Machine},
				StreamID, Reason),
			maybe_alarm_connection_buffer(State1, ConnBefore);
		{ok, GoAway={goaway, _, _, _}, HTTP2Machine} ->
			goaway(State#state{http2_machine=HTTP2Machine}, GoAway);
		{send, SendData, HTTP2Machine} ->
			%% We may need to send an alarm for each of the streams sending data.
			State1 = lists:foldl(
				fun({StreamID, _, _}, S) -> maybe_send_data_alarm(S, HTTP2Machine0, StreamID) end,
				send_data(maybe_ack(State#state{http2_machine=HTTP2Machine}, Frame), SendData, []),
				SendData),
			maybe_reset_idle_timeout(State1);
		{error, {stream_error, StreamID, Reason, Human}, HTTP2Machine} ->
			%% A rejected header list removes the stream, and its
			%% queued DATA, before reset_stream/3 would sample.
			ConnBefore = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine0),
			reset_stream(State#state{http2_machine=HTTP2Machine},
				StreamID, {stream_error, Reason, Human}, ConnBefore);
		{error, Error={connection_error, _, _}, HTTP2Machine} ->
			terminate(State#state{http2_machine=HTTP2Machine}, Error)
	end.

%% `Increment` was just counted against the connection window.
%% `Flow` is what handlers have asked to read.
window_changed(State=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0, flow=Flow}, Increment) ->
	case cow_http2_machine:ensure_window(Flow + Increment, HTTP2Machine0) of
		ok ->
			State;
		{ok, Update, HTTP2Machine} ->
			ok = maybe_socket_error(State, Transport:send(Socket,
				cow_http2:window_update(Update))),
			State#state{http2_machine=HTTP2Machine}
	end.

%% We use this opportunity to mark the HTTP/2 status as connected
%% if we were still waiting for a SETTINGS frame.
maybe_ack(State=#state{http2_status=settings}, Frame) ->
	maybe_ack(State#state{http2_status=connected}, Frame);
%% Do not reset the idle timeout here. Receiving the frame already
%% did when a request is in progress. With no request, the ack must
%% not keep the connection alive.
maybe_ack(State=#state{socket=Socket, transport=Transport}, Frame) ->
	case Frame of
		{settings, _} ->
			ok = maybe_socket_error(State, Transport:send(Socket, cow_http2:settings_ack()));
		{ping, Opaque} ->
			ok = maybe_socket_error(State, Transport:send(Socket, cow_http2:ping_ack(Opaque)));
		_ -> ok
	end,
	State.

data_frame(State0=#state{opts=Opts, flow=Flow0, streams=Streams}, StreamID, IsFin, Data) ->
	case Streams of
		#{StreamID := Stream=#stream{status=running, flow=StreamFlow, state=StreamState0}} ->
			try cowboy_stream:data(StreamID, IsFin, Data, StreamState0) of
				{Commands, StreamState} ->
					%% Remove the amount of data received from the flow.
					%% We may receive more data than we requested. We ensure
					%% that the flow value doesn't go lower than 0.
					Size = byte_size(Data),
					Flow = max(0, Flow0 - Size),
					%% We would normally update the window when changing the flow
					%% value. But because we are running commands, which themselves
					%% may update the window, and we want to avoid updating the
					%% window twice in a row, we first run the commands and then
					%% only update the window a flow command was executed. We know
					%% that it was because the flow value changed in the state.
					State1 = State0#state{flow=Flow,
						streams=Streams#{StreamID => Stream#stream{
							flow=max(0, StreamFlow - Size), state=StreamState}}},
					State = commands(State1, StreamID, Commands),
					case State of
						%% No flow command was executed. We must update the window
						%% because we changed the flow value earlier.
						#state{flow=Flow} ->
							update_window(State, StreamID);
						%% Otherwise the window was updated already.
						_ ->
							State
					end
			catch Class:Exception:Stacktrace ->
				cowboy:log(cowboy_stream:make_error_log(data,
					[StreamID, IsFin, Data, StreamState0],
					Class, Exception, Stacktrace), Opts),
				reset_stream(State0, StreamID, {internal_error, {Class, Exception},
					'Unhandled exception in cowboy_stream:data/4.'})
			end;
		%% Stream handlers are not used for the data when relaying.
		#{StreamID := Stream=#stream{status={relaying, Relay}}} ->
			relay_data(State0, StreamID, Stream, Relay, IsFin, Data);
		%% The handler is no longer reading this stream.
		#{} ->
			window_changed(State0, byte_size(Data))
	end.

headers_frame(State, StreamID, IsFin, Headers,
		PseudoHeaders=#{method := <<"CONNECT">>}, _)
		when map_size(PseudoHeaders) =:= 2 ->
	early_error(State, StreamID, IsFin, Headers, PseudoHeaders, 501,
		'The CONNECT method is currently not implemented. (RFC7231 4.3.6)');
headers_frame(State, StreamID, IsFin, Headers,
		PseudoHeaders=#{method := <<"TRACE">>}, _) ->
	early_error(State, StreamID, IsFin, Headers, PseudoHeaders, 501,
		'The TRACE method is currently not implemented. (RFC7231 4.3.8)');
headers_frame(State, StreamID, IsFin, Headers, PseudoHeaders=#{authority := Authority}, BodyLen) ->
	headers_frame_parse_host(State, StreamID, IsFin, Headers, PseudoHeaders, BodyLen, Authority);
headers_frame(State, StreamID, IsFin, Headers, PseudoHeaders, BodyLen) ->
	{<<"host">>, Authority} = lists:keyfind(<<"host">>, 1, Headers),
	headers_frame_parse_host(State, StreamID, IsFin, Headers, PseudoHeaders, BodyLen, Authority).

headers_frame_parse_host(State=#state{opts=Opts}, StreamID, IsFin, Headers, PseudoHeaders, BodyLen, Authority) ->
	case byte_size(Authority) > maps:get(max_authority_length, Opts, 255) of
		true ->
			reset_stream(State, StreamID, {stream_error, protocol_error,
				'The request authority is longer than configuration allows. (RFC7540 8.1.2.3)'});
		false ->
			headers_frame_parse_host1(State, StreamID, IsFin, Headers, PseudoHeaders, BodyLen, Authority)
	end.

headers_frame_parse_host1(State=#state{ref=Ref, peer=Peer, sock=Sock, cert=Cert, proxy_header=ProxyHeader},
		StreamID, IsFin, Headers, PseudoHeaders=#{method := Method, scheme := Scheme, path := PathWithQs},
		BodyLen, Authority) ->
	try cow_http_hd:parse_host(Authority) of
		{Host, Port0} ->
			Port = ensure_port(Scheme, Port0),
			{Path, Qs} = cow_http:parse_fullpath(PathWithQs),
			Req0 = #{
				ref => Ref,
				pid => self(),
				streamid => StreamID,
				peer => Peer,
				sock => Sock,
				cert => Cert,
				method => Method,
				scheme => Scheme,
				host => Host,
				port => Port,
				path => Path,
				qs => Qs,
				version => 'HTTP/2',
				headers => headers_to_map(Headers, #{}),
				has_body => IsFin =:= nofin,
				body_length => BodyLen
			},
			%% We add the PROXY header information if any.
			Req1 = case ProxyHeader of
				undefined -> Req0;
				_ -> Req0#{proxy_header => ProxyHeader}
			end,
			%% We add the protocol information for extended CONNECTs.
			Req = case PseudoHeaders of
				#{protocol := Protocol} -> Req1#{protocol => Protocol};
				_ -> Req1
			end,
			headers_frame(State, StreamID, Req)
	catch _:_ ->
		reset_stream(State, StreamID, {stream_error, protocol_error,
			'The :authority pseudo-header is invalid. (RFC7540 8.1.2.3)'})
	end.

ensure_port(<<"http">>, undefined) -> 80;
ensure_port(<<"https">>, undefined) -> 443;
ensure_port(_, Port) -> Port.

%% This function is necessary to properly handle duplicate headers
%% and the special-case cookie header.
headers_to_map([], Acc) ->
	Acc;
headers_to_map([{Name, Value}|Tail], Acc0) ->
	Acc = case Acc0 of
		%% The cookie header does not use proper HTTP header lists.
		#{Name := Value0} when Name =:= <<"cookie">> ->
			Acc0#{Name => << Value0/binary, "; ", Value/binary >>};
		#{Name := Value0} ->
			Acc0#{Name => << Value0/binary, ", ", Value/binary >>};
		_ ->
			Acc0#{Name => Value}
	end,
	headers_to_map(Tail, Acc).

headers_frame(State=#state{opts=Opts, streams=Streams}, StreamID, Req) ->
	try cowboy_stream:init(StreamID, Req, Opts) of
		{Commands, StreamState} ->
			%% The receive path does not restart the idle timeout
			%% when no stream exists yet. This request does.
			State1 = case Streams =:= #{} of
				true -> State#state{idle_timeout_num=0};
				false -> State
			end,
			commands(State1#state{
				streams=Streams#{StreamID => #stream{
					method=maps:get(method, Req),
					state=StreamState}}},
				StreamID, Commands)
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(init,
			[StreamID, Req, Opts],
			Class, Exception, Stacktrace), Opts),
		reset_stream(State, StreamID, {internal_error, {Class, Exception},
			'Unhandled exception in cowboy_stream:init/3.'})
	end.

early_error(State0=#state{ref=Ref, opts=Opts, peer=Peer},
		StreamID, _IsFin, Headers, #{method := Method},
		StatusCode0, HumanReadable) ->
	%% We automatically terminate the stream but it is not an error
	%% per se (at least not in the first implementation).
	Reason = {stream_error, no_error, HumanReadable},
	%% The partial Req is minimal for now. We only have one case
	%% where it can be called (when a method is completely disabled).
	%% @todo Fill in the other elements.
	PartialReq = #{
		ref => Ref,
		peer => Peer,
		method => Method,
		headers => headers_to_map(Headers, #{})
	},
	RespHeaders0 = #{<<"content-length">> => <<"0">>},
	Resp = {response, StatusCode0, RespHeaders0, <<>>},
	try cowboy_stream:early_error(StreamID, Reason, PartialReq, Resp, Opts) of
		{response, StatusCode, RespHeaders, RespBody} ->
			case maybe_invalid_response_headers(RespHeaders, State0) of
				error_terminate ->
					reset_stream(State0, StreamID,
						{internal_error, invalid_response_header,
							'An invalid response header was detected.'});
				{ok, RespHeaders1} ->
					State1 = send_response(State0, StreamID, StatusCode, RespHeaders1, RespBody),
					early_reset_if_open(State1, StreamID)
			end
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(early_error,
			[StreamID, Reason, PartialReq, Resp, Opts],
			Class, Exception, Stacktrace), Opts),
		%% We still need to send an error response, so send what we initially
		%% wanted to send. It's better than nothing.
		State1 = send_headers(State0, StreamID, fin, StatusCode0, RespHeaders0),
		early_reset_if_open(State1, StreamID)
	end.

%% The response is finished. If the request body is still open,
%% reset the stream. No handler reserved flow.
%% A normal unread body does not count toward the reset rate.
early_reset_if_open(State0=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0}, StreamID) ->
	case cow_http2_machine:get_stream_local_state(StreamID, HTTP2Machine0) of
		{ok, fin, _} ->
			ok = maybe_socket_error(State0, Transport:send(Socket,
				cow_http2:rst_stream(StreamID, no_error))),
			{ok, HTTP2Machine} = cow_http2_machine:reset_stream(
				StreamID, HTTP2Machine0),
			State0#state{http2_machine=HTTP2Machine};
		_ ->
			State0
	end.

rst_stream_frame(State=#state{streams=Streams0, children=Children0}, StreamID, Reason) ->
	case maps:take(StreamID, Streams0) of
		{#stream{state=StreamState}, Streams} ->
			terminate_stream_handler(State, StreamID, Reason, StreamState),
			Children = cowboy_children:shutdown(Children0, StreamID),
			cancel_rate_limit(State#state{streams=Streams, children=Children});
		error ->
			State
	end.

cancel_rate_limit(State0=#state{cancel_rate_num=Num0, cancel_rate_time=Time}) ->
	case Num0 - 1 of
		0 ->
			CurrentTime = erlang:monotonic_time(millisecond),
			if
				CurrentTime < Time ->
					terminate(State0, {connection_error, enhance_your_calm,
						'Stream cancel rate larger than configuration allows. Flood? (CVE-2023-44487)'});
				true ->
					%% When the option has a period of infinity we cannot reach this clause.
					init_cancel_rate_limiting(State0, CurrentTime)
			end;
		Num ->
			State0#state{cancel_rate_num=Num}
	end.

ignored_frame(State=#state{http2_machine=HTTP2Machine0}) ->
	case cow_http2_machine:ignored_frame(HTTP2Machine0) of
		{ok, HTTP2Machine} ->
			State#state{http2_machine=HTTP2Machine};
		{error, Error={connection_error, _, _}, HTTP2Machine} ->
			terminate(State#state{http2_machine=HTTP2Machine}, Error)
	end.

%% HTTP/2 timeouts.

timeout(State=#state{http2_machine=HTTP2Machine0}, Name, TRef) ->
	case cow_http2_machine:timeout(Name, TRef, HTTP2Machine0) of
		{ok, HTTP2Machine} ->
			State#state{http2_machine=HTTP2Machine};
		{error, Error={connection_error, _, _}, HTTP2Machine} ->
			terminate(State#state{http2_machine=HTTP2Machine}, Error)
	end.

%% Erlang messages.

down(State0=#state{opts=Opts, children=Children0}, Pid, Msg) ->
	State = case cowboy_children:down(Children0, Pid) of
		%% The stream was terminated already.
		{ok, undefined, Children} ->
			State0#state{children=Children};
		%% The stream is still running.
		{ok, StreamID, Children} ->
			info(State0#state{children=Children}, StreamID, Msg);
		%% The process was unknown.
		error ->
			cowboy:log(warning, "Received EXIT signal ~p for unknown process ~p.~n",
				[Msg, Pid], Opts),
			State0
	end,
	if
		State#state.http2_status =:= closing, State#state.streams =:= #{} ->
			terminate(State, {stop, normal, 'The connection is going away.'});
		true ->
			State
	end.

info(State=#state{opts=Opts, http2_machine=HTTP2Machine, streams=Streams}, StreamID, Msg) ->
	case Streams of
		#{StreamID := Stream=#stream{state=StreamState0}} ->
			try cowboy_stream:info(StreamID, Msg, StreamState0) of
				{Commands, StreamState} ->
					commands(State#state{streams=Streams#{StreamID => Stream#stream{state=StreamState}}},
						StreamID, Commands)
			catch Class:Exception:Stacktrace ->
				cowboy:log(cowboy_stream:make_error_log(info,
					[StreamID, Msg, StreamState0],
					Class, Exception, Stacktrace), Opts),
				reset_stream(State, StreamID, {internal_error, {Class, Exception},
					'Unhandled exception in cowboy_stream:info/3.'})
			end;
		_ ->
			case cow_http2_machine:is_lingering_stream(StreamID, HTTP2Machine) of
				true ->
					ok;
				false ->
					cowboy:log(warning, "Received message ~p for unknown stream ~p.",
						[Msg, StreamID], Opts)
			end,
			State
	end.

%% Stream handler commands.
%%
%% @todo Kill the stream if it tries to send a response, headers,
%% data or push promise when the stream is closed or half-closed.

commands(State, _, []) ->
	State;
%% Error responses are sent only if a response wasn't sent already.
commands(State=#state{http2_machine=HTTP2Machine}, StreamID,
		[{error_response, StatusCode, Headers, Body}|Tail]) ->
	case cow_http2_machine:get_stream_local_state(StreamID, HTTP2Machine) of
		{ok, idle, _} ->
			commands(State, StreamID, [{response, StatusCode, Headers, Body}|Tail]);
		_ ->
			commands(State, StreamID, Tail)
	end;
%% Send an informational response.
commands(State0, StreamID, [{inform, StatusCode, Headers}|Tail]) ->
	case maybe_invalid_response_headers(Headers, State0) of
		error_terminate ->
			reset_stream(State0, StreamID,
				{internal_error, invalid_response_header,
					'An invalid response header was detected in an informational response.'});
		{ok, Headers1} ->
			State1 = send_headers(State0, StreamID, idle, StatusCode, Headers1),
			State = maybe_reset_idle_timeout(State1),
			commands(State, StreamID, Tail)
	end;
%% Send response headers.
commands(State0, StreamID, [{response, StatusCode, Headers, Body}|Tail]) ->
	case maybe_invalid_response_headers(Headers, State0) of
		error_terminate ->
			reset_stream(State0, StreamID,
				{internal_error, invalid_response_header,
					'An invalid response header was detected.'});
		{ok, Headers1} ->
			State1 = send_response(State0, StreamID, StatusCode, Headers1, Body),
			State = maybe_reset_idle_timeout(State1),
			commands(State, StreamID, Tail)
	end;
%% Send response headers.
commands(State0=#state{streams=Streams}, StreamID, [{headers, StatusCode, Headers}|Tail]) ->
	case maybe_invalid_response_headers(Headers, State0) of
		error_terminate ->
			reset_stream(State0, StreamID,
				{internal_error, invalid_response_header,
					'An invalid response header was detected.'});
		{ok, Headers1} ->
			#{StreamID := #stream{method=Method}} = Streams,
			IsFin = case Method of
				<<"HEAD">> -> fin;
				_ -> nofin
			end,
			State1 = send_headers(State0, StreamID, IsFin, StatusCode, Headers1),
			State = maybe_reset_idle_timeout(State1),
			commands(State, StreamID, Tail)
	end;
%% Send a response body chunk.
commands(State0=#state{streams=Streams}, StreamID, [{data, IsFin, Data}|Tail]) ->
	State = case Streams of
		%% HEAD has no body. The headers already ended the stream.
		#{StreamID := #stream{method= <<"HEAD">>}} ->
			State0;
		_ ->
			case maybe_send_data(State0, StreamID, IsFin, Data, []) of
				{data_sent, State1} ->
					maybe_reset_idle_timeout(State1);
				{no_data_sent, State1} ->
					State1
			end
	end,
	commands(State, StreamID, Tail);
%% Send trailers.
commands(State0=#state{streams=Streams}, StreamID, [{trailers, Trailers}|Tail]) ->
	case Streams of
		%% HEAD has no trailer section. (RFC9112 6.3)
		#{StreamID := #stream{method= <<"HEAD">>}} ->
			commands(State0, StreamID, Tail);
		_ ->
			case maybe_invalid_response_headers(Trailers, State0) of
				error_terminate ->
					reset_stream(State0, StreamID,
						{internal_error, invalid_response_header,
							'An invalid response header was detected in trailers.'});
				{ok, Trailers1} ->
					State = case maybe_send_data(State0, StreamID, fin,
							{trailers, maps:to_list(Trailers1)}, []) of
						{data_sent, State1} ->
							maybe_reset_idle_timeout(State1);
						{no_data_sent, State1} ->
							State1
					end,
					commands(State, StreamID, Tail)
			end
	end;
%% Send a push promise.
%%
%% @todo Responses sent as a result of a push_promise request
%% must not send push_promise frames themselves.
%%
%% @todo We should not send push_promise frames when we are
%% in the closing http2_status.
commands(State0=#state{socket=Socket, transport=Transport, http2_machine=HTTP2Machine0},
		StreamID, [{push, Method, Scheme, Host, Port, Path, Qs, Headers0}|Tail]) ->
	case maybe_invalid_push_headers(Headers0, State0) of
		error_terminate ->
			reset_stream(State0, StreamID,
				{internal_error, invalid_response_header,
					'An invalid response header was detected in push promise.'});
		{ok, Headers1} ->
			Authority = case {Scheme, Port} of
				{<<"http">>, 80} -> Host;
				{<<"https">>, 443} -> Host;
				_ -> iolist_to_binary([Host, $:, integer_to_binary(Port)])
			end,
			PathWithQs = iolist_to_binary(case Qs of
				<<>> -> Path;
				_ -> [Path, $?, Qs]
			end),
			PseudoHeaders = #{
				method => Method,
				scheme => Scheme,
				authority => Authority,
				path => PathWithQs
			},
			%% We need to make sure the header value is binary before we can
			%% create the Req object, as it expects them to be flat.
			Headers = maps:to_list(maps:map(fun(_, V) -> iolist_to_binary(V) end, Headers1)),
			State = case cow_http2_machine:prepare_push_promise(StreamID, HTTP2Machine0,
					PseudoHeaders, Headers) of
				{ok, PromisedStreamID, HeaderBlock, HTTP2Machine} ->
					State1 = State0#state{http2_machine=HTTP2Machine},
					ok = maybe_socket_error(State1, Transport:send(Socket,
						cow_http2:push_promise(StreamID, PromisedStreamID, HeaderBlock))),
					State2 = maybe_reset_idle_timeout(State1),
					headers_frame(State2, PromisedStreamID, fin, Headers, PseudoHeaders, 0);
				{error, no_push} ->
					State0
			end,
			commands(State, StreamID, Tail)
	end;
%% Read the request body.
commands(State0=#state{flow=Flow, streams=Streams}, StreamID, [{flow, Size}|Tail]) ->
	#{StreamID := Stream=#stream{flow=StreamFlow}} = Streams,
	State = update_window(State0#state{flow=Flow + Size,
		streams=Streams#{StreamID => Stream#stream{flow=StreamFlow + Size}}},
		StreamID),
	commands(State, StreamID, Tail);
%% Supervise a child process.
commands(State=#state{children=Children}, StreamID, [{spawn, Pid, Shutdown}|Tail]) ->
	 commands(State#state{children=cowboy_children:up(Children, Pid, StreamID, Shutdown)},
		StreamID, Tail);
%% Error handling.
commands(State, StreamID, [Error = {internal_error, _, _}|_Tail]) ->
	%% @todo Do we want to run the commands after an internal_error?
	%% @todo Do we even allow commands after?
	%% @todo Only reset when the stream still exists.
	reset_stream(State, StreamID, Error);
%% Upgrade to HTTP/2. This is triggered by cowboy_http2 itself.
%%
%% We do not need to reset the idle timeout on send because it
%% hasn't been set yet. This is called from init/12.
commands(State=#state{socket=Socket, transport=Transport, http2_status=upgrade},
		StreamID, [{switch_protocol, Headers, ?MODULE, _}|Tail]) ->
	case maybe_invalid_response_headers(Headers, State) of
		error_terminate ->
			reset_stream(State, StreamID,
				{internal_error, invalid_response_header,
					'An invalid response header was detected when upgrading to HTTP/2.'});
		{ok, Headers1} ->
			%% @todo This 101 response needs to be passed through stream handlers.
			ok = maybe_socket_error(State, Transport:send(Socket,
				cow_http:response(101, 'HTTP/1.1', maps:to_list(Headers1)))),
			commands(State, StreamID, Tail)
	end;
%% Use a different protocol within the stream (CONNECT :protocol).
%% @todo Make sure we error out when the feature is disabled.
%% There are two data_delivery: stream_handlers and relay.
%% The former just has the data go through stream handlers
%% like normal requests. The latter relays data directly.
%%
%% @todo When relaying there might be some data that is
%%       in stream handlers and that need to be received,
%%       depending on whether the protocol sends data
%%       before processing the response.
commands(State0=#state{flow=Flow, streams=Streams}, StreamID,
		[{switch_protocol, Headers, _Mod, ModState=#{data_delivery := relay}}|Tail]) ->
	case maybe_invalid_response_headers(Headers, State0) of
		error_terminate ->
			reset_stream(State0, StreamID,
				{internal_error, invalid_response_header,
					'An invalid response header was detected when switching protocols.'});
		{ok, Headers1} ->
			State1 = info(State0, StreamID, {headers, 200, Headers1}),
			#{StreamID := Stream} = Streams,
			#{data_delivery_pid := RelayPid} = ModState,
			%% WINDOW_UPDATE frames updating the window will be sent after
			%% the first DATA frame has been received.
			RelayFlow = maps:get(data_delivery_flow, ModState, 131072),
			RelayN = maps:get(data_delivery_n, ModState, 100),
			%% An alarm may have already fired while this stream was running.
			Out = relay_initial_out(State1, StreamID),
			State = State1#state{flow=Flow + RelayFlow, streams=Streams#{StreamID => Stream#stream{
				status={relaying, #relay{flow=RelayFlow, pid=RelayPid,
					n=RelayN, left=RelayN, out=Out}},
				flow=RelayFlow}}},
			commands(State, StreamID, Tail)
	end;
commands(State0, StreamID, [{switch_protocol, Headers, _Mod, _ModState}|Tail]) ->
	case maybe_invalid_response_headers(Headers, State0) of
		error_terminate ->
			reset_stream(State0, StreamID,
				{internal_error, invalid_response_header,
					'An invalid response header was detected when switching protocols.'});
		{ok, Headers1} ->
			State = info(State0, StreamID, {headers, 200, Headers1}),
			commands(State, StreamID, Tail)
	end;
%% Set options dynamically.
commands(State, StreamID, [{set_options, _Opts}|Tail]) ->
	commands(State, StreamID, Tail);
commands(State, StreamID, [stop|_Tail]) ->
	%% @todo Do we want to run the commands after a stop?
	%% @todo Do we even allow commands after?
	stop_stream(State, StreamID);
%% Log event.
commands(State=#state{opts=Opts}, StreamID, [Log={log, _, _, _}|Tail]) ->
	cowboy:log(Log, Opts),
	commands(State, StreamID, Tail).

%% Relay data delivery commands.

relay_command(State0, StreamID, {data, IsFin, Data, Ref}) ->
	%% The payload is queued before the ack. An alarm on in that
	%% command blocks this send.
	State = commands(State0, StreamID, [{data, IsFin, Data}]),
	case State of
		#state{streams=#{StreamID := #stream{status={relaying,
				#relay{out=open, pid=Pid}}}}} ->
			Pid ! {'$cowboy_relay_data', {self(), StreamID}, {ack, Ref}},
			State;
		#state{streams=Streams=#{StreamID := Stream=#stream{status={relaying,
				Relay=#relay{out={blocked, undefined}}}}}} ->
			State#state{streams=Streams#{StreamID => Stream#stream{
				status={relaying, Relay#relay{out={blocked, Ref}}}}}};
		_ ->
			State
	end;
%% When going active mode again we set the RelayFlow again
%% and update the window if necessary. An acknowledgement
%% that arrived while reading was disabled is applied now.
relay_command(State=#state{flow=Flow, streams=Streams}, StreamID, active) ->
	case Streams of
		#{StreamID := Stream=#stream{status={relaying,
				#relay{flow=RelayFlow, left=Left}}}} ->
			State1 = State#state{flow=Flow + RelayFlow, streams=Streams#{
				StreamID => Stream#stream{flow=RelayFlow}}},
			relay_active(State1, StreamID, Left);
		%% The stream may already be gone.
		_ ->
			State
	end;
%% When going passive mode we don't update the window
%% since we have not incremented it.
relay_command(State=#state{flow=Flow, streams=Streams}, StreamID, passive) ->
	case Streams of
		#{StreamID := Stream=#stream{status={relaying, _}, flow=StreamFlow}} ->
			State#state{flow=Flow - StreamFlow,
				streams=Streams#{StreamID => Stream#stream{flow=0}}};
		%% The stream may already be gone.
		_ ->
			State
	end;
relay_command(State=#state{streams=Streams}, StreamID, ack) ->
	case Streams of
		%% A relay process may acknowledge while reading is disabled.
		%% Remember the acknowledgement and do not replenish the
		%% window.
		#{StreamID := Stream=#stream{flow=0,
				status={relaying, Relay=#relay{left=0}}}} ->
			State#state{streams=Streams#{StreamID => Stream#stream{
				status={relaying, Relay#relay{left=acked}}}}};
		#{StreamID := #stream{status={relaying, #relay{left=0}}}} ->
			relay_ack(State, StreamID);
		%% The stream may already be gone, or it may no longer be
		%% waiting. A late acknowledgement must not kill the connection.
		_ ->
			State
	end.

%% A relay created while a buffer is already full missed the on edge.
relay_initial_out(#state{opts=Opts, http2_machine=HTTP2Machine}, StreamID) ->
	MaxConn = maps:get(max_connection_buffer_size, Opts, 16000000),
	MaxStream = maps:get(max_stream_buffer_size, Opts, 8000000),
	ConnSize = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine),
	case cow_http2_machine:get_stream_local_buffer_size(StreamID, HTTP2Machine) of
		{ok, StreamSize} when ConnSize < MaxConn, StreamSize < MaxStream ->
			open;
		{error, closed} when ConnSize < MaxConn ->
			open;
		_ ->
			{blocked, undefined}
	end.

%% Empty DATA is not relayed. The session parses the payload,
%% and an empty payload carries nothing. Padding still consumed
%% flow-control credit, so the connection window is restored.
%% While an acknowledgement is outstanding the stream window
%% stays shut.
relay_data(State, _, _, #relay{left=Left}, _, <<>>) when Left =:= 0; Left =:= acked ->
	update_connection_window(State);
relay_data(State, StreamID, _, #relay{}, _, <<>>) ->
	update_window(State, StreamID);
%% A frame received while waiting is delivered. The stream window
%% is not replenished, so the peer stops once the advertised window
%% is exhausted. The connection window is restored so other streams
%% can proceed.
relay_data(State, StreamID, _, #relay{left=Left, pid=RelayPid}, IsFin, Data)
		when Left =:= 0; Left =:= acked ->
	RelayPid ! {'$cowboy_relay_data', {self(), StreamID}, IsFin, Data},
	update_connection_window(State);
relay_data(State=#state{streams=Streams}, StreamID, Stream,
		Relay=#relay{pid=RelayPid, left=Left}, IsFin, Data) when Left > 0 ->
	RelayPid ! {'$cowboy_relay_data', {self(), StreamID}, IsFin, Data},
	case Left of
		1 ->
			RelayPid ! {'$cowboy_relay_data', {self(), StreamID}, need_ack},
			update_connection_window(State#state{streams=Streams#{
				StreamID => Stream#stream{status={relaying,
					Relay#relay{left=0}}}}});
		%% The flow value is left unchanged so update_window/2 keeps
		%% the configured window, with the usual thresholds.
		_ ->
			update_window(State#state{streams=Streams#{StreamID =>
				Stream#stream{status={relaying,
					Relay#relay{left=Left - 1}}}}}, StreamID)
	end.

relay_active(State, StreamID, acked) ->
	relay_ack(State, StreamID);
%% Still waiting for the handler to acknowledge. The stream
%% window stays shut. The connection window may move.
relay_active(State, _, 0) ->
	update_connection_window(State);
relay_active(State, StreamID, _) ->
	update_window(State, StreamID).

%% The acknowledgement resumes stream window updates.
relay_ack(State=#state{streams=Streams}, StreamID) ->
	#{StreamID := Stream=#stream{status={relaying,
		Relay=#relay{n=N}}}} = Streams,
	update_window(State#state{streams=Streams#{StreamID =>
		Stream#stream{status={relaying, Relay#relay{left=N}}}}}, StreamID).

%% Replenish the connection window only. A paused relay keeps
%% its stream window so the peer cannot send more on that stream
%% than was already advertised.
update_connection_window(State0=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0, flow=Flow}) ->
	case cow_http2_machine:ensure_window(Flow, HTTP2Machine0) of
		ok ->
			State0;
		{ok, Increment, HTTP2Machine} ->
			State = State0#state{http2_machine=HTTP2Machine},
			ok = maybe_socket_error(State, Transport:send(Socket,
				cow_http2:window_update(Increment))),
			maybe_reset_idle_timeout(State)
	end.

%% Tentatively update the window after the flow was updated.

update_window(State0=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0, flow=Flow, streams=Streams}, StreamID) ->
	{Data1, HTTP2Machine2} = case cow_http2_machine:ensure_window(Flow, HTTP2Machine0) of
		ok -> {<<>>, HTTP2Machine0};
		{ok, Increment1, HTTP2Machine1} -> {cow_http2:window_update(Increment1), HTTP2Machine1}
	end,
	{Data2, HTTP2Machine} = case Streams of
		#{StreamID := #stream{flow=StreamFlow}} ->
			case cow_http2_machine:ensure_window(StreamID, StreamFlow, HTTP2Machine2) of
				ok ->
					{<<>>, HTTP2Machine2};
				{ok, Increment2, HTTP2Machine3} ->
					{cow_http2:window_update(StreamID, Increment2), HTTP2Machine3}
			end;
		_ ->
			%% Don't update the stream's window if it stopped.
			{<<>>, HTTP2Machine2}
	end,
	State = State0#state{http2_machine=HTTP2Machine},
	case {Data1, Data2} of
		{<<>>, <<>>} ->
			State;
		_ ->
			ok = maybe_socket_error(State, Transport:send(Socket, [Data1, Data2])),
			maybe_reset_idle_timeout(State)
	end.

%% Send the response, trailers or data.

send_response(State0=#state{streams=Streams, http2_machine=HTTP2Machine0},
		StreamID, StatusCode, Headers, Body) ->
	%% early_error/7 sends a response before the stream is stored.
	Method = case Streams of
		#{StreamID := #stream{method=Method0}} -> Method0;
		_ -> undefined
	end,
	Size = case Body of
		_ when Method =:= <<"HEAD">> -> 0;
		{sendfile, _, Bytes, _} -> Bytes;
		_ -> iolist_size(Body)
	end,
	case Size of
		0 ->
			State = send_headers(State0, StreamID, fin, StatusCode, Headers),
			maybe_terminate_stream(State, StreamID, fin);
		_ ->
			{ok, _IsFin, HeaderBlock, HTTP2Machine}
				= cow_http2_machine:prepare_headers(StreamID, HTTP2Machine0, nofin,
					#{status => cow_http:status_to_integer(StatusCode)},
					headers_to_list(Headers)),
			{_, State} = maybe_send_data(State0#state{http2_machine=HTTP2Machine},
				StreamID, fin, Body, [cow_http2:headers(StreamID, nofin, HeaderBlock)]),
			State
	end.

send_headers(State0=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0}, StreamID, IsFin0, StatusCode, Headers) ->
	{ok, IsFin, HeaderBlock, HTTP2Machine}
		= cow_http2_machine:prepare_headers(StreamID, HTTP2Machine0, IsFin0,
			#{status => cow_http:status_to_integer(StatusCode)},
			headers_to_list(Headers)),
	State = State0#state{http2_machine=HTTP2Machine},
	ok = maybe_socket_error(State, Transport:send(Socket,
		cow_http2:headers(StreamID, IsFin, HeaderBlock))),
	State.

%% The set-cookie header is special; we can only send one cookie per header.
headers_to_list(Headers0=#{<<"set-cookie">> := SetCookies}) ->
	Headers = maps:to_list(maps:remove(<<"set-cookie">>, Headers0)),
	Headers ++ [{<<"set-cookie">>, Value} || Value <- SetCookies];
headers_to_list(Headers) ->
	maps:to_list(Headers).

%% The push command already carries the host that becomes :authority.
maybe_invalid_push_headers(#{<<"host">> := _}, _) ->
	error_terminate;
maybe_invalid_push_headers(Headers, State) ->
	maybe_invalid_response_headers(Headers, State).

maybe_invalid_response_headers(Headers, #state{opts=Opts}) ->
	case maps:get(invalid_response_headers, Opts, error_terminate) of
		error_terminate ->
			validate_response_headers(maps:next(maps:iterator(Headers)), #{});
		ignore ->
			{ok, Headers}
	end.

%% Each set-cookie list element is its own field value.
validate_response_headers({<<"set-cookie">>, Values, It}, Acc)
		when is_list(Values) ->
	try ensure_set_cookie(Values) of
		Checked ->
			validate_response_headers(maps:next(It),
				Acc#{<<"set-cookie">> => Checked})
	catch error:_ ->
		error_terminate
	end;
%% HTTP/2 field names must be lowercase tokens. (RFC9113 8.2.1)
validate_response_headers({Name, Value, It}, Acc) ->
	try Acc#{cow_http:ensure_token_lowercase(Name) =>
			cow_http:ensure_field_value(iolist_to_binary(Value))} of
		Acc1 ->
			validate_response_headers(maps:next(It), Acc1)
	catch error:_ ->
		error_terminate
	end;
validate_response_headers(none, Acc) ->
	{ok, Acc}.

%% Each list element is one cookie.
ensure_set_cookie(Values) ->
	[cow_http:ensure_field_value(iolist_to_binary(Value)) || Value <- Values].

maybe_send_data(State0=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0}, StreamID, IsFin, Data0, Prefix) ->
	Data = case is_tuple(Data0) of
		false -> {data, Data0};
		true -> Data0
	end,
	case cow_http2_machine:send_or_queue_data(StreamID, HTTP2Machine0, IsFin, Data) of
		{ok, HTTP2Machine} ->
			State1 = State0#state{http2_machine=HTTP2Machine},
			%% If we have prefix data (like a HEADERS frame) we need to send it
			%% even if we do not send any DATA frames.
			WasDataSent = case Prefix of
				[] ->
					no_data_sent;
				_ ->
					ok = maybe_socket_error(State1, Transport:send(Socket, Prefix)),
					data_sent
			end,
			State = maybe_send_data_alarm(State1, HTTP2Machine0, StreamID),
			{WasDataSent, State};
		{send, SendData, HTTP2Machine} ->
			State = #state{http2_status=Status, streams=Streams}
				= send_data(State0#state{http2_machine=HTTP2Machine}, SendData, Prefix),
			%% Terminate the connection if we are closing and all streams have completed.
			if
				Status =:= closing, Streams =:= #{} ->
					terminate(State, {stop, normal, 'The connection is going away.'});
				true ->
					{data_sent, maybe_send_data_alarm(State, HTTP2Machine0, StreamID)}
			end
	end.

send_data(State0=#state{transport=Transport, opts=Opts}, SendData, Prefix) ->
	{Acc, State} = prepare_data(State0, SendData, [], Prefix),
	Sendfile = maps:get(sendfile, Opts, true) andalso Transport:name() =:= tcp,
	Fds = send_acc(State, Acc, Sendfile, [], 0, #{}),
	maps:foreach(fun(_, Fd) -> file:close(Fd) end, Fds),
	send_data_terminate(State, SendData).

%% If not using TCP sendfile coalesce file chunk to reduce calls to the TLS
%% connection process
send_acc(State, [], _, Buffer, _, Fds) ->
	ok = send_buffer(State, Buffer),
	Fds;
send_acc(State, [{sendfile, Offset, Bytes, Path}|Tail], Sendfile, Buffer, _, Fds)
		when Sendfile; Bytes =:= 0; Bytes > ?FILE_COALESCE_LIMIT ->
	ok = send_buffer(State, Buffer),
	{ok, _} = maybe_socket_error(State, sendfile(State, Path, Offset, Bytes)),
	send_acc(State, Tail, Sendfile, [], 0, Fds);
send_acc(State, [{sendfile, Offset, Bytes, Path}|Tail], Sendfile, Buffer, FileBytes, Fds0)
		when FileBytes + Bytes > ?FILE_COALESCE_LIMIT ->
	%% Read before flushing so if we fail to read we terminate on a frame boundary
	{Bin, Fds} = read_file(State, Path, Offset, Bytes, Fds0),
	ok = send_buffer(State, [Bin|Buffer]),
	send_acc(State, Tail, Sendfile, [], 0, Fds);
send_acc(State, [{sendfile, Offset, Bytes, Path}|Tail], Sendfile, Buffer, FileBytes, Fds0) ->
	{Bin, Fds} = read_file(State, Path, Offset, Bytes, Fds0),
	send_acc(State, Tail, Sendfile, [Bin|Buffer], FileBytes + Bytes, Fds);
send_acc(State, [Data|Tail], Sendfile, Buffer, FileBytes, Fds) ->
	send_acc(State, Tail, Sendfile, [Data|Buffer], FileBytes, Fds).

send_buffer(_, []) ->
	ok;
send_buffer(State=#state{socket=Socket, transport=Transport}, Buffer) ->
	ok = maybe_socket_error(State, Transport:send(Socket, lists:reverse(Buffer))).

sendfile(#state{socket=Socket, transport=Transport, opts=Opts}, Path, Offset, Bytes) ->
	case maps:get(sendfile, Opts, true) of
		true -> Transport:sendfile(Socket, Path, Offset, Bytes);
		false -> ranch_transport:sendfile(Transport, Socket, Path, Offset, Bytes, [])
	end.

read_file(State, Path, Offset, Bytes, Fds0) ->
	{Fd, Fds} = case Fds0 of
		#{Path := Fd0} ->
			{Fd0, Fds0};
		_ ->
			case file:open(Path, [read, raw, binary]) of
				{ok, Fd0} ->
					{Fd0, Fds0#{Path => Fd0}};
				{error, OpenError} ->
					terminate(State, {internal_error, {sendfile, OpenError},
						'File open error when sending response body.'})
			end
	end,
	case file:pread(Fd, Offset, Bytes) of
		{ok, Bin} when byte_size(Bin) =:= Bytes ->
			{Bin, Fds};
		{error, ReadError} ->
			terminate(State, {internal_error, {sendfile, ReadError},
				'File read error when sending response body.'});
		_ ->
			terminate(State, {internal_error, {sendfile, truncated}, 'File changed size.'})
	end.

send_data_terminate(State, []) ->
	State;
send_data_terminate(State0, [{StreamID, IsFin, _}|Tail]) ->
	State = maybe_terminate_stream(State0, StreamID, IsFin),
	send_data_terminate(State, Tail).

prepare_data(State, [], Acc, []) ->
	{lists:reverse(Acc), State};
prepare_data(State, [], Acc, Buffer) ->
	{lists:reverse([lists:reverse(Buffer)|Acc]), State};
prepare_data(State0, [{StreamID, IsFin, SendData}|Tail], Acc0, Buffer0) ->
	{Acc, Buffer, State} = prepare_data(State0, StreamID, IsFin, SendData, Acc0, Buffer0),
	prepare_data(State, Tail, Acc, Buffer).

prepare_data(State, _, _, [], Acc, Buffer) ->
	{Acc, Buffer, State};
prepare_data(State0, StreamID, IsFin, [FrameData|Tail], Acc, Buffer) ->
	FrameIsFin = case Tail of
		[] -> IsFin;
		_ -> nofin
	end,
	case prepare_data_frame(State0, StreamID, FrameIsFin, FrameData) of
		{{MoreData, Sendfile}, State} when is_tuple(Sendfile) ->
			case Buffer of
				[] ->
					prepare_data(State, StreamID, IsFin, Tail,
						[Sendfile, MoreData|Acc], []);
				_ ->
					prepare_data(State, StreamID, IsFin, Tail,
						[Sendfile, lists:reverse([MoreData|Buffer])|Acc], [])
			end;
		{MoreData, State} ->
			prepare_data(State, StreamID, IsFin, Tail,
				Acc, [MoreData|Buffer])
	end.

prepare_data_frame(State, StreamID, IsFin, {data, Data}) ->
	{cow_http2:data(StreamID, IsFin, Data),
		State};
prepare_data_frame(State, StreamID, IsFin, Sendfile={sendfile, _, Bytes, _}) ->
	{{cow_http2:data_header(StreamID, IsFin, Bytes), Sendfile},
		State};
%% The stream is terminated in cow_http2_machine:prepare_trailers.
prepare_data_frame(State=#state{http2_machine=HTTP2Machine0},
		StreamID, nofin, {trailers, Trailers}) ->
	{ok, HeaderBlock, HTTP2Machine}
		= cow_http2_machine:prepare_trailers(StreamID, HTTP2Machine0, Trailers),
	{cow_http2:headers(StreamID, fin, HeaderBlock),
		State#state{http2_machine=HTTP2Machine}}.

%% After we have sent or queued data we may need to set or clear an alarm.
%% We do this by comparing the HTTP2Machine buffer state before/after for
%% the relevant streams.
maybe_send_data_alarm(State=#state{opts=Opts, http2_machine=HTTP2Machine}, HTTP2Machine0, StreamID) ->
	ConnBufferSizeBefore = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine0),
	ConnBufferSizeAfter = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine),
	{ok, StreamBufferSizeBefore} = cow_http2_machine:get_stream_local_buffer_size(StreamID, HTTP2Machine0),
	%% When the stream ends up closed after it finished sending data,
	%% we do not want to trigger an alarm. We act as if the buffer
	%% size did not change.
	StreamBufferSizeAfter = case cow_http2_machine:get_stream_local_buffer_size(StreamID, HTTP2Machine) of
		{ok, BSA} -> BSA;
		{error, closed} -> StreamBufferSizeBefore
	end,
	MaxConnBufferSize = maps:get(max_connection_buffer_size, Opts, 16000000),
	MaxStreamBufferSize = maps:get(max_stream_buffer_size, Opts, 8000000),
	%% I do not want to document these internal events yet. I am not yet
	%% convinced it should be {alarm, Name, on|off} and not {internal_event, E}
	%% or something else entirely. Though alarms are probably right.
	State1 = if
		ConnBufferSizeBefore >= MaxConnBufferSize, ConnBufferSizeAfter < MaxConnBufferSize ->
			connection_alarm(State, connection_buffer_full, off);
		ConnBufferSizeBefore < MaxConnBufferSize, ConnBufferSizeAfter >= MaxConnBufferSize ->
			connection_alarm(State, connection_buffer_full, on);
		StreamBufferSizeBefore >= MaxStreamBufferSize, StreamBufferSizeAfter < MaxStreamBufferSize ->
			stream_alarm(State, StreamID, stream_buffer_full, off);
		StreamBufferSizeBefore < MaxStreamBufferSize, StreamBufferSizeAfter >= MaxStreamBufferSize ->
			stream_alarm(State, StreamID, stream_buffer_full, on);
		true ->
			State
	end,
	%% Finishing the stream replaces its size with the size from
	%% before, so this downward cross raises no alarm.
	relay_release_if_closed(State1, StreamID).

connection_alarm(State0=#state{streams=Streams}, Name, Value) ->
	lists:foldl(fun(StreamID, State) ->
		stream_alarm(State, StreamID, Name, Value)
	end, State0, maps:keys(Streams)).

%% on blocks the relay. off releases it only when both buffers
%% are back under their max. One off is not enough on its own:
%% the other buffer may still be full.
stream_alarm(State, StreamID, Name, Value) ->
	State1 = case Value of
		on ->
			relay_block(State, StreamID);
		off ->
			relay_release(State, StreamID)
	end,
	info(State1, StreamID, {alarm, Name, Value}).

relay_block(State=#state{streams=Streams}, StreamID) ->
	case Streams of
		#{StreamID := Stream=#stream{status={relaying,
				Relay=#relay{out=open}}}} ->
			State#state{streams=Streams#{StreamID => Stream#stream{
				status={relaying, Relay#relay{out={blocked, undefined}}}}}};
		_ ->
			State
	end.

relay_release(State=#state{opts=Opts, http2_machine=HTTP2Machine,
		streams=Streams}, StreamID) ->
	case Streams of
		#{StreamID := Stream=#stream{status={relaying,
				#relay{out={blocked, _}}}}} ->
			MaxConn = maps:get(max_connection_buffer_size, Opts, 16000000),
			MaxStream = maps:get(max_stream_buffer_size, Opts, 8000000),
			ConnSize = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine),
			StreamUnder = case cow_http2_machine:get_stream_local_buffer_size(
					StreamID, HTTP2Machine) of
				{ok, Size} ->
					Size < MaxStream;
				%% Nothing of this stream remains queued.
				{error, closed} ->
					true;
				_ ->
					false
			end,
			case ConnSize < MaxConn andalso StreamUnder of
				true ->
					State#state{streams=Streams#{StreamID =>
						relay_open(StreamID, Stream)}};
				false ->
					State
			end;
		_ ->
			State
	end.

relay_release_if_closed(State=#state{opts=Opts, http2_machine=HTTP2Machine},
		StreamID) ->
	MaxConn = maps:get(max_connection_buffer_size, Opts, 16000000),
	ConnSize = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine),
	case cow_http2_machine:get_stream_local_buffer_size(StreamID, HTTP2Machine) of
		{error, closed} when ConnSize < MaxConn ->
			relay_release(State, StreamID);
		_ ->
			State
	end.

relay_open(StreamID, Stream=#stream{status={relaying,
		Relay=#relay{pid=Pid, out={blocked, Ref}}}}) when is_reference(Ref) ->
	Pid ! {'$cowboy_relay_data', {self(), StreamID}, {ack, Ref}},
	Stream#stream{status={relaying, Relay#relay{out=open}}};
relay_open(_, Stream=#stream{status={relaying,
		Relay=#relay{out={blocked, undefined}}}}) ->
	Stream#stream{status={relaying, Relay#relay{out=open}}}.

%% Queued DATA was discarded. The connection buffer can cross
%% under its max without a send, so the usual alarm does not run.
%% Streams still at or over their own max stay blocked.
maybe_alarm_connection_buffer(State=#state{opts=Opts, http2_machine=HTTP2Machine,
		streams=Streams}, ConnBefore) ->
	MaxConn = maps:get(max_connection_buffer_size, Opts, 16000000),
	ConnAfter = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine),
	case ConnBefore >= MaxConn andalso ConnAfter < MaxConn of
		true ->
			MaxStream = maps:get(max_stream_buffer_size, Opts, 8000000),
			lists:foldl(fun(StreamID, S) ->
				case cow_http2_machine:get_stream_local_buffer_size(StreamID, HTTP2Machine) of
					{ok, Size} when Size < MaxStream ->
						stream_alarm(S, StreamID, connection_buffer_full, off);
					%% Nothing of this stream remains queued.
					{error, closed} ->
						stream_alarm(S, StreamID, connection_buffer_full, off);
					_ ->
						S
				end
			end, State, maps:keys(Streams));
		false ->
			State
	end.

%% Terminate a stream or the connection.

%% We may have to cancel streams even if we receive multiple
%% GOAWAY frames as the LastStreamID value may be lower than
%% the one previously received.
%%
%% We do not reset the idle timeout on send here. We already
%% disabled it if we initiated shutdown; and we already reset
%% it if the client sent a GOAWAY frame.
goaway(State0=#state{socket=Socket, transport=Transport, http2_machine=HTTP2Machine0,
		http2_status=Status, streams=Streams0}, {goaway, LastStreamID, Reason, _})
		when Status =:= connected; Status =:= closing_initiated; Status =:= closing ->
	Streams = goaway_streams(State0, maps:to_list(Streams0), LastStreamID,
		{stop, {goaway, Reason}, 'The connection is going away.'}, []),
	State1 = State0#state{streams=maps:from_list(Streams)},
	if
		Status =:= connected; Status =:= closing_initiated ->
			{OurLastStreamID, HTTP2Machine} =
				cow_http2_machine:set_last_streamid(HTTP2Machine0),
			State = State1#state{http2_status=closing, http2_machine=HTTP2Machine},
			ok = maybe_socket_error(State, Transport:send(Socket,
				cow_http2:goaway(OurLastStreamID, no_error, <<>>))),
			State;
		true ->
			State1
	end;
%% We terminate the connection immediately if it hasn't fully been initialized.
goaway(State, {goaway, _, Reason, _}) ->
	terminate(State, {stop, {goaway, Reason}, 'The connection is going away.'}).

%% Cancel client-initiated streams that are above LastStreamID.
goaway_streams(_, [], _, _, Acc) ->
	Acc;
goaway_streams(State, [{StreamID, #stream{state=StreamState}}|Tail], LastStreamID, Reason, Acc)
		when StreamID > LastStreamID, (StreamID rem 2) =:= 0 ->
	terminate_stream_handler(State, StreamID, Reason, StreamState),
	goaway_streams(State, Tail, LastStreamID, Reason, Acc);
goaway_streams(State, [Stream|Tail], LastStreamID, Reason, Acc) ->
	goaway_streams(State, Tail, LastStreamID, Reason, [Stream|Acc]).

%% A server that is attempting to gracefully shut down a connection SHOULD send
%% an initial GOAWAY frame with the last stream identifier set to 2^31-1 and a
%% NO_ERROR code. This signals to the client that a shutdown is imminent and
%% that initiating further requests is prohibited. After allowing time for any
%% in-flight stream creation (at least one round-trip time), the server can send
%% another GOAWAY frame with an updated last stream identifier. This ensures
%% that a connection can be cleanly shut down without losing requests.

-spec initiate_closing(#state{}, _) -> #state{}.

initiate_closing(State=#state{http2_status=connected, socket=Socket,
		transport=Transport, opts=Opts}, Reason) ->
	ok = maybe_socket_error(State, Transport:send(Socket,
		cow_http2:goaway(16#7fffffff, no_error, <<>>))),
	Timeout = maps:get(goaway_initial_timeout, Opts, 1000),
	Message = {goaway_initial_timeout, Reason},
	set_timeout(State#state{http2_status=closing_initiated}, Timeout, Message);
initiate_closing(State=#state{http2_status=Status}, _Reason)
		when Status =:= closing_initiated; Status =:= closing ->
	%% This happens if sys:terminate/2,3 is called twice or if the supervisor
	%% tells us to shutdown after sys:terminate/2,3 is called or vice versa.
	State;
initiate_closing(State, Reason) ->
	terminate(State, {stop, stop_reason(Reason), 'The connection is going away.'}).

%% Switch to 'closing' state and stop accepting new streams.

-spec closing(#state{}, Reason :: term()) -> #state{}.

closing(State=#state{streams=Streams}, Reason) when Streams =:= #{} ->
	terminate(State, Reason);
closing(State0=#state{http2_status=closing_initiated,
		http2_machine=HTTP2Machine0, socket=Socket, transport=Transport},
		Reason) ->
	%% Stop accepting new streams.
	{LastStreamID, HTTP2Machine} =
		cow_http2_machine:set_last_streamid(HTTP2Machine0),
	State = State0#state{http2_status=closing, http2_machine=HTTP2Machine},
	ok = maybe_socket_error(State, Transport:send(Socket,
		cow_http2:goaway(LastStreamID, no_error, <<>>))),
	closing(State, Reason);
closing(State=#state{http2_status=closing, opts=Opts}, Reason) ->
	%% If client sent GOAWAY, we may already be in 'closing' but without the
	%% goaway complete timeout set.
	Timeout = maps:get(goaway_complete_timeout, Opts, 3000),
	Message = {goaway_complete_timeout, Reason},
	set_timeout(State, Timeout, Message).

stop_reason({stop, Reason, _}) -> Reason;
stop_reason(Reason) -> Reason.

%% Function copied from cowboy_http.
maybe_socket_error(State, {error, closed}) ->
	terminate(State, {socket_error, closed, 'The socket has been closed.'});
maybe_socket_error(State, Reason) ->
	maybe_socket_error(State, Reason, 'An error has occurred on the socket.').

maybe_socket_error(_, Result = ok, _) ->
	Result;
maybe_socket_error(_, Result = {ok, _}, _) ->
	Result;
maybe_socket_error(State, {error, Reason}, Human) ->
	terminate(State, {socket_error, Reason, Human}).

-spec terminate(#state{} | undefined, _) -> no_return().

terminate(undefined, Reason) ->
	exit({shutdown, Reason});
terminate(State=#state{socket=Socket, transport=Transport, http2_status=Status,
		http2_machine=HTTP2Machine, streams=Streams, children=Children}, Reason)
		when Status =:= connected; Status =:= closing_initiated; Status =:= closing ->
	%% @todo We might want to optionally send the Reason value
	%% as debug data in the GOAWAY frame here. Perhaps more.
	if
		Status =:= connected; Status =:= closing_initiated ->
			%% We are terminating so it's OK if we can't send the GOAWAY anymore.
			_ = Transport:send(Socket, cow_http2:goaway(
				cow_http2_machine:get_last_streamid(HTTP2Machine),
				terminate_reason(Reason), <<>>));
		%% We already sent the GOAWAY frame.
		Status =:= closing ->
			ok
	end,
	terminate_all_streams(State, maps:to_list(Streams), Reason),
	cowboy_children:terminate(Children),
	%% @todo Don't linger on connection errors.
	terminate_linger(State),
	exit({shutdown, Reason});
%% We are not fully connected so we can just terminate the connection.
terminate(_State, Reason) ->
	exit({shutdown, Reason}).

terminate_reason({connection_error, Reason, _}) -> Reason;
terminate_reason({stop, _, _}) -> no_error;
terminate_reason({socket_error, _, _}) -> internal_error;
terminate_reason({internal_error, _, _}) -> internal_error.

terminate_all_streams(_, [], _) ->
	ok;
terminate_all_streams(State, [{StreamID, #stream{state=StreamState}}|Tail], Reason) ->
	terminate_stream_handler(State, StreamID, Reason, StreamState),
	terminate_all_streams(State, Tail, Reason).

%% This code is copied from cowboy_http.
terminate_linger(State=#state{socket=Socket, transport=Transport, opts=Opts}) ->
	case Transport:shutdown(Socket, write) of
		ok ->
			%% Release the socket on process exit. See erlang/otp#9529.
			_ = Transport:setopts(Socket, [{linger, {true, 0}}]),
			case maps:get(linger_timeout, Opts, 1000) of
				0 ->
					ok;
				infinity ->
					terminate_linger_before_loop(State, undefined, Transport:messages());
				Timeout ->
					TimerRef = erlang:start_timer(Timeout, self(), linger_timeout),
					terminate_linger_before_loop(State, TimerRef, Transport:messages())
			end;
		{error, _} ->
			ok
	end.

terminate_linger_before_loop(State, TimerRef, Messages) ->
	%% We may already be in active mode when we do this
	%% but it's OK because we are shutting down anyway.
	%%
	%% We specially handle the socket error to terminate
	%% when an error occurs.
	case setopts_active(State) of
		ok ->
			terminate_linger_loop(State, TimerRef, Messages);
		{error, _} ->
			ok
	end.

%% State of the linger loop when handling system messages.
-type linger_misc() :: {linger, #state{}, reference() | undefined, tuple()}.

terminate_linger_loop(State=#state{parent=Parent, socket=Socket},
		TimerRef, Messages) ->
	receive
		{OK, Socket, _} when OK =:= element(1, Messages) ->
			terminate_linger_loop(State, TimerRef, Messages);
		{Closed, Socket} when Closed =:= element(2, Messages) ->
			ok;
		{Error, Socket, _} when Error =:= element(3, Messages) ->
			ok;
		{Passive, Socket} when Passive =:= tcp_passive; Passive =:= ssl_passive ->
			terminate_linger_before_loop(State, TimerRef, Messages);
		{timeout, TimerRef, linger_timeout} ->
			terminate_linger_timeout(State, Messages);
		{timeout, TimerRef, {send_timeout, Deadline}} ->
			terminate_send_timeout(State, Messages, Deadline);
		{system, From, Request} ->
			sys:handle_system_msg(Request, From, Parent, ?MODULE, [],
				{linger, State, TimerRef, Messages});
		_ ->
			terminate_linger_loop(State, TimerRef, Messages)
	end.

%% {linger, {true, 0}} avoids the port leak (erlang/otp#9529) but
%% makes the kernel discard unsent data and reset the connection
%% (cowboy#1753). sendfile has already reached the kernel when it
%% returns; gen_tcp:send may return with data still queued in
%% inet_drv. When the linger timeout fires we wait up to
%% send_timeout for that queue to drain, then disable linger.
%% Restoring {true, N} would block the scheduler on close, and
%% leaving {true, 0} would discard the data. The deadline is fixed
%% when the linger timeout fires, so a slow client cannot hold the
%% process open. After we disable linger the operating system may
%% keep sending. We do the same while the listener or the node is
%% shutting down; the Ranch shutdown timeout may kill the process
%% first and reset the connection.
terminate_linger_timeout(State=#state{socket=Socket, transport=Transport}, Messages) ->
	case Transport:getopts(Socket, [send_timeout]) of
		{ok, [{send_timeout, infinity}]} ->
			terminate_send_timeout(State, Messages, infinity);
		{ok, [{send_timeout, SendTimeout}]} ->
			terminate_send_timeout(State, Messages,
				erlang:monotonic_time(millisecond) + SendTimeout);
		_ ->
			ok
	end.

terminate_send_timeout(State=#state{socket=Socket, transport=Transport},
		Messages, Deadline) ->
	case Transport:getstat(Socket, [send_pend]) of
		{ok, [{send_pend, 0}]} ->
			_ = Transport:setopts(Socket, [{linger, {false, 0}}]),
			ok;
		%% The socket backend does not report send_pend: its
		%% gen_tcp:send only returns once the kernel has accepted
		%% all the data, so nothing is ever queued.
		{ok, []} ->
			_ = Transport:setopts(Socket, [{linger, {false, 0}}]),
			ok;
		{ok, [{send_pend, _}]} ->
			Now = erlang:monotonic_time(millisecond),
			if
				Deadline =:= infinity; Now < Deadline ->
					TimerRef = erlang:start_timer(100, self(), {send_timeout, Deadline}),
					terminate_linger_loop(State, TimerRef, Messages);
				true ->
					ok
			end;
		_ ->
			ok
	end.

%% @todo Don't send an RST_STREAM if one was already sent.
%%
%% When resetting the stream we are technically sending data
%% on the socket. However due to implementation complexities
%% we do not attempt to reset the idle timeout on send.
reset_stream(State=#state{http2_machine=HTTP2Machine}, StreamID, Error) ->
	ConnBefore = cow_http2_machine:get_connection_local_buffer_size(HTTP2Machine),
	reset_stream(State, StreamID, Error, ConnBefore).

reset_stream(State0=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0}, StreamID, Error, ConnBefore) ->
	Reason = case Error of
		{internal_error, _, _} -> internal_error;
		{stream_error, Reason0, _} -> Reason0
	end,
	ok = maybe_socket_error(State0, Transport:send(Socket,
		cow_http2:rst_stream(StreamID, Reason))),
	State1 = case cow_http2_machine:reset_stream(StreamID, HTTP2Machine0) of
		{ok, HTTP2Machine} ->
			terminate_stream(State0#state{http2_machine=HTTP2Machine}, StreamID, Error);
		{error, not_found} ->
			terminate_stream(State0, StreamID, Error)
	end,
	case reset_rate(State1) of
		{ok, State} ->
			maybe_alarm_connection_buffer(State, ConnBefore);
		error ->
			terminate(State1, {connection_error, enhance_your_calm,
				'Stream reset rate larger than configuration allows. Flood? (CVE-2019-9514)'})
	end.

reset_rate(State0=#state{reset_rate_num=Num0, reset_rate_time=Time}) ->
	case Num0 - 1 of
		0 ->
			CurrentTime = erlang:monotonic_time(millisecond),
			if
				CurrentTime < Time ->
					error;
				true ->
					%% When the option has a period of infinity we cannot reach this clause.
					{ok, init_reset_rate_limiting(State0, CurrentTime)}
			end;
		Num ->
			{ok, State0#state{reset_rate_num=Num}}
	end.

stop_stream(State=#state{http2_machine=HTTP2Machine}, StreamID) ->
	case cow_http2_machine:get_stream_local_state(StreamID, HTTP2Machine) of
		%% When the stream terminates normally (without sending RST_STREAM)
		%% and no response was sent, we need to send a proper response back to the client.
		%% We delay the termination of the stream until the response is fully sent.
		{ok, idle, _} ->
			info(stopping(State, StreamID), StreamID, {response, 204, #{}, <<>>});
		%% When a response was sent but not terminated, we need to close the stream.
		%% We delay the termination of the stream until the response is fully sent.
		{ok, nofin, fin} ->
			stopping(State, StreamID);
		%% We only send a final DATA frame if there isn't one queued yet.
		{ok, nofin, _} ->
			info(stopping(State, StreamID), StreamID, {data, fin, <<>>});
		%% When a response was sent fully we can terminate the stream,
		%% regardless of the stream being in half-closed or closed state.
		_ ->
			terminate_stream(State, StreamID)
	end.

stopping(State=#state{streams=Streams}, StreamID) ->
	#{StreamID := Stream} = Streams,
	State#state{streams=Streams#{StreamID => Stream#stream{status=stopping}}}.

%% If we finished sending data and the stream is stopping, terminate it.
maybe_terminate_stream(State=#state{streams=Streams}, StreamID, fin) ->
	case Streams of
		#{StreamID := #stream{status=stopping}} ->
			terminate_stream(State, StreamID);
		_ ->
			State
	end;
maybe_terminate_stream(State, _, _) ->
	State.

%% When the stream stops normally without reading the request
%% body fully we need to tell the client to stop sending it.
%% We do this by sending an RST_STREAM with reason NO_ERROR. (RFC7540 8.1.0)
terminate_stream(State0=#state{socket=Socket, transport=Transport,
		http2_machine=HTTP2Machine0}, StreamID) ->
	State = case cow_http2_machine:get_stream_local_state(StreamID, HTTP2Machine0) of
		{ok, fin, _} ->
			ok = maybe_socket_error(State0, Transport:send(Socket,
				cow_http2:rst_stream(StreamID, no_error))),
			{ok, HTTP2Machine} = cow_http2_machine:reset_stream(StreamID, HTTP2Machine0),
			State0#state{http2_machine=HTTP2Machine};
		{error, closed} ->
			State0
	end,
	terminate_stream(State, StreamID, normal).

%% Drop this stream's remaining flow so later window updates do not
%% keep its reservation. DATA that arrives afterwards is accounted
%% when that frame is received.
terminate_stream(State=#state{flow=Flow, streams=Streams0, children=Children0}, StreamID, Reason) ->
	case maps:take(StreamID, Streams0) of
		{#stream{flow=StreamFlow, state=StreamState}, Streams} ->
			terminate_stream_handler(State, StreamID, Reason, StreamState),
			Children = cowboy_children:shutdown(Children0, StreamID),
			State#state{flow=Flow - StreamFlow, streams=Streams, children=Children};
		error ->
			State
	end.

terminate_stream_handler(#state{opts=Opts}, StreamID, Reason, StreamState) ->
	try
		cowboy_stream:terminate(StreamID, Reason, StreamState)
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(terminate,
			[StreamID, Reason, StreamState],
			Class, Exception, Stacktrace), Opts)
	end.

%% System callbacks.

-spec system_continue(_, _, {#state{}, binary()} | linger_misc()) -> ok.

system_continue(_, _, {linger, State, TimerRef, Messages}) ->
	terminate_linger_loop(State, TimerRef, Messages);
system_continue(_, _, {State, Buffer}) ->
	before_loop(State, Buffer).

-spec system_terminate(any(), _, _, {#state{}, binary()} | linger_misc()) -> no_return().

%% We are already closing the connection. We stop immediately instead
%% of waiting for the rest of the linger timeout and for queued data
%% to be sent, so that we exit with the reason given to sys:terminate/2,3.
%% The socket is reset because {linger, {true, 0}} is set.
system_terminate(Reason0, _, _, {linger, _, _, _}) ->
	Reason = {stop, {exit, Reason0}, 'sys:terminate/2,3 was called.'},
	exit({shutdown, Reason});
system_terminate(Reason0, _, _, {State, Buffer}) ->
	Reason = {stop, {exit, Reason0}, 'sys:terminate/2,3 was called.'},
	before_loop(initiate_closing(State, Reason), Buffer).

-spec system_code_change(Misc, _, _, _) -> {ok, Misc}
	when Misc::{#state{}, binary()} | linger_misc().

system_code_change(Misc, _, _, _) ->
	{ok, Misc}.
