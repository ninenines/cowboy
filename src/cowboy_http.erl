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

%% @todo Worth renaming to cowboy_http1.
%% @todo Change use of cow_http to cow_http1 where appropriate.
-module(cowboy_http).

-export([init/6]).
-export([loop/1]).

-export([system_continue/3]).
-export([system_terminate/4]).
-export([system_code_change/4]).

-type opts() :: #{
	active_n => pos_integer(),
	alpn_default_protocol => http | http2,
	chunked => boolean(),
	compress_buffering => boolean(),
	compress_threshold => non_neg_integer(),
	connection_type => worker | supervisor,
	dynamic_buffer => false | {pos_integer(), pos_integer()},
	dynamic_buffer_initial_average => non_neg_integer(),
	dynamic_buffer_initial_size => pos_integer(),
	env => cowboy_middleware:env(),
	hibernate => boolean(),
	http10_keepalive => boolean(),
	idle_timeout => timeout(),
	inactivity_timeout => timeout(),
	initial_stream_flow_size => pos_integer(),
	invalid_response_headers => error_terminate | ignore,
	linger_timeout => timeout(),
	logger => module(),
	max_authority_length => non_neg_integer(),
	max_authorization_header_value_length => non_neg_integer(),
	max_cookie_header_value_length => non_neg_integer(),
	max_empty_lines => non_neg_integer(),
	max_header_name_length => non_neg_integer(),
	max_header_value_length => non_neg_integer(),
	max_headers => non_neg_integer(),
	max_keepalive => non_neg_integer(),
	max_method_length => non_neg_integer(),
	max_request_line_length => non_neg_integer(),
	max_skip_body_length => non_neg_integer(),
	metrics_callback => cowboy_metrics_h:metrics_callback(),
	metrics_req_filter => fun((cowboy_req:req()) -> map()),
	metrics_resp_headers_filter => fun((cowboy:http_headers()) -> cowboy:http_headers()),
	middlewares => [module()],
	protocols => [http | http2],
	proxy_header => boolean(),
	request_timeout => timeout(),
	reset_idle_timeout_on_send => boolean(),
	sendfile => boolean(),
	shutdown_timeout => timeout(),
	stream_handlers => [module()],
	tracer_callback => cowboy_tracer_h:tracer_callback(),
	tracer_flags => [atom()],
	tracer_match_specs => cowboy_tracer_h:tracer_match_specs(),
	%% Open ended because configured stream handlers might add options.
	_ => _
}.
-export_type([opts/0]).

-record(ps_request_line, {
	empty_lines = 0 :: non_neg_integer()
}).

-record(ps_header, {
	method = undefined :: binary(),
	authority = undefined :: binary() | undefined,
	path = undefined :: binary(),
	qs = undefined :: binary(),
	version = undefined :: cowboy:http_version(),
	%% A list of fields, newest first, until the header block ends.
	headers = undefined :: cowboy:http_headers() | [{binary(), binary()}] | undefined,
	num_headers = 0 :: non_neg_integer(),
	name = undefined :: binary() | undefined
}).

-record(ps_body, {
	length :: non_neg_integer() | undefined,
	received = 0 :: non_neg_integer(),
	transfer_decode_fun :: fun((binary(), cow_http_te:state()) -> cow_http_te:decode_ret()),
	transfer_decode_state :: cow_http_te:state()
}).

-record(ps_trailer, {
}).

-record(stream, {
	id = undefined :: cowboy_stream:streamid(),
	%% Stream handlers and their state.
	state = undefined :: {module(), any()},
	%% Request method.
	method = undefined :: binary(),
	%% Client HTTP version for this stream.
	version = undefined :: cowboy:http_version(),
	%% Unparsed te header. Used to know if we can send trailers.
	te :: undefined | binary(),
	%% Expected body size.
	local_expected_size = undefined :: undefined | non_neg_integer(),
	%% Sent body size.
	local_sent_size = 0 :: non_neg_integer()
}).

-type stream() :: #stream{}.

-record(state, {
	parent :: pid(),
	ref :: ranch:ref(),
	socket :: inet:socket(),
	transport :: module(),
	proxy_header :: undefined | ranch_proxy_header:proxy_info(),
	opts = #{} :: cowboy:opts(),
	buffer = <<>> :: binary(),

	%% Some options may be overriden for the current stream.
	overriden_opts = #{} :: cowboy:opts(),

	%% Remote address and port for the connection.
	peer = undefined :: {inet:ip_address(), inet:port_number()},

	%% Local address and port for the connection.
	sock = undefined :: {inet:ip_address(), inet:port_number()},

	%% Client certificate (TLS only).
	cert :: undefined | binary(),

	timer = undefined :: undefined | reference(),

	%% Whether we are currently receiving data from the socket.
	active = true :: boolean(),

	%% Identifier for the stream currently being read (or waiting to be received).
	in_streamid = 1 :: pos_integer(),

	%% Parsing state for the current stream or stream-to-be.
	in_state = #ps_request_line{} :: #ps_request_line{} | #ps_header{} | #ps_body{} | #ps_trailer{} | ps_next_request,

	%% Flow requested for the current stream.
	flow = infinity :: non_neg_integer() | infinity,

	%% Dynamic buffer moving average and current buffer size.
	dynamic_buffer_size :: pos_integer() | false,
	dynamic_buffer_moving_average :: float(),

	%% Whether we finished writing data for the current stream.
	out_state = wait :: wait | chunked | streaming | done,

	%% The connection will be closed after this stream.
	last_streamid = undefined :: pos_integer(),

	%% Current HTTP/1.1 stream.
	stream = undefined :: undefined | stream(),

	%% Children processes created by streams.
	children = cowboy_children:init() :: cowboy_children:children(),

	%% A no-body request that arrived in one buffer. The next identical
	%% bytes skip the parser. The binary is a copy so the packet can be freed.
	req_cache = undefined :: undefined | {binary(), cowboy_req:req()}
}).

-include_lib("cowlib/include/cow_inline.hrl").
-include_lib("cowlib/include/cow_parse.hrl").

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
	State = #state{
		parent=Parent, ref=Ref, socket=Socket,
		transport=Transport, proxy_header=ProxyHeader, opts=Opts,
		peer=Peer, sock=Sock, cert=Cert,
		dynamic_buffer_size=init_dynamic_buffer_size(Opts),
		dynamic_buffer_moving_average=maps:get(dynamic_buffer_initial_average, Opts, 0.0),
		last_streamid=maps:get(max_keepalive, Opts, 1000)},
	safe_setopts_active(State),
	before_loop(set_timeout(State, request_timeout)).

-include("cowboy_dynamic_buffer.hrl").

setopts_active(#state{socket=Socket, transport=Transport, opts=Opts}) ->
	N = maps:get(active_n, Opts, 1),
	Transport:setopts(Socket, [{active, N}]).

safe_setopts_active(State) ->
	ok = maybe_socket_error(State, setopts_active(State)).

active(State) ->
	safe_setopts_active(State),
	State#state{active=true}.

passive(State=#state{socket=Socket, transport=Transport}) ->
	ok = maybe_socket_error(State, Transport:setopts(Socket, [{active, false}])),
	Messages = Transport:messages(),
	flush_passive(Socket, Messages),
	State#state{active=false}.

flush_passive(Socket, Messages) ->
	receive
		{Passive, Socket} when Passive =:= element(4, Messages);
				%% Hardcoded for compatibility with Ranch 1.x.
				Passive =:= tcp_passive; Passive =:= ssl_passive ->
			flush_passive(Socket, Messages)
	after 0 ->
		ok
	end.

before_loop(State0=#state{in_state=ps_next_request, stream=undefined}) ->
	next_request(State0);
before_loop(State=#state{opts=#{hibernate := true}}) ->
	proc_lib:hibernate(?MODULE, loop, [State]);
before_loop(State) ->
	loop(State).

%% The socket already delivered a binary. Appending it to an empty
%% buffer would allocate a second copy of the same bytes.
-spec append_buffer(binary(), binary()) -> binary().
append_buffer(<<>>, Data) ->
	Data;
append_buffer(Buffer, Data) ->
	<<Buffer/binary, Data/binary>>.

next_request(State0=#state{buffer=Buffer}) ->
	%% Switch back to the request_timeout.
	State1 = set_timeout(State0, request_timeout),
	State = State1#state{in_state=#ps_request_line{}},
	case Buffer of
		<<>> -> before_loop(State);
		_ -> parse(Buffer, State)
	end.

-spec loop(#state{}) -> no_return().

loop(State=#state{parent=Parent, socket=Socket, transport=Transport, opts=Opts,
		buffer=Buffer, timer=TimerRef, children=Children, in_streamid=InStreamID,
		last_streamid=LastStreamID}) ->
	Messages = Transport:messages(),
	InactivityTimeout = maps:get(inactivity_timeout, Opts, 300000),
	receive
		%% Discard data coming in after the last request
		%% we want to process was received fully.
		{OK, Socket, Data} when OK =:= element(1, Messages), InStreamID > LastStreamID ->
			State1 = maybe_resize_buffer(State, Data),
			before_loop(State1);
		%% Socket messages.
		{OK, Socket, Data} when OK =:= element(1, Messages) ->
			%% A response ACKs a bodyless request. Quickack only while
			%% a body or trailers are still expected, so a small GET
			%% does not pay for the setsockopt.
			case State#state.in_state of
				#ps_body{} -> maybe_quickack(Transport, Socket);
				#ps_trailer{} -> maybe_quickack(Transport, Socket);
				_ -> ok
			end,
			State1 = maybe_resize_buffer(State, Data),
			parse(append_buffer(Buffer, Data), State1);
		{Closed, Socket} when Closed =:= element(2, Messages) ->
			terminate(State, {socket_error, closed, 'The socket has been closed.'});
		{Error, Socket, Reason} when Error =:= element(3, Messages) ->
			terminate(State, {socket_error, Reason, 'An error has occurred on the socket.'});
		{Passive, Socket} when Passive =:= element(4, Messages);
				%% Hardcoded for compatibility with Ranch 1.x.
				Passive =:= tcp_passive; Passive =:= ssl_passive ->
			%% A leftover passive message would undo passive/1.
			case State#state.active of
				true ->
					safe_setopts_active(State);
				false ->
					ok
			end,
			before_loop(State);
		%% Timeouts.
		{timeout, Ref, {shutdown, Pid}} ->
			cowboy_children:shutdown_timeout(Children, Ref, Pid),
			before_loop(State);
		{timeout, TimerRef, Reason} ->
			timeout(State, Reason);
		{timeout, _, _} ->
			before_loop(State);
		%% System messages.
		{'EXIT', Parent, shutdown} ->
			Reason = {stop, {exit, shutdown}, 'Parent process requested shutdown.'},
			before_loop(initiate_closing(State, Reason));
		{'EXIT', Parent, Reason} ->
			terminate(State, {stop, {exit, Reason}, 'Parent process terminated.'});
		{system, From, Request} ->
			sys:handle_system_msg(Request, From, Parent, ?MODULE, [], State);
		%% Messages pertaining to a stream.
		{{Pid, StreamID}, Msg} when Pid =:= self() ->
			before_loop(info(State, StreamID, Msg));
		%% Exit signal from children.
		Msg = {'EXIT', Pid, _} ->
			before_loop(down(State, Pid, Msg));
		%% Calls from supervisor module.
		{'$gen_call', From, Call} ->
			cowboy_children:handle_supervisor_call(Call, From, Children, ?MODULE),
			before_loop(State);
		%% Unknown messages.
		Msg ->
			cowboy:log(warning, "Received stray message ~p.~n", [Msg], Opts),
			before_loop(State)
	after InactivityTimeout ->
		terminate(State, {internal_error, timeout, 'No message or data received before timeout.'})
	end.

%% TCP_QUICKACK (Linux option 12). Cleared by the stack after one ACK,
%% so each packet we need acknowledged asks for it again. Other
%% systems reject it.
maybe_quickack(Transport, Socket) ->
	_ = Transport:setopts(Socket, [{raw, 6, 12, <<1:32/native>>}]),
	ok.

%% For HTTP/1.1 we have two types of timeouts: the request_timeout
%% is used when there is no currently ongoing request. This means
%% that we are not currently sending or receiving data and that
%% the next data to be received will be a new request. The
%% request_timeout is set once when we no longer have ongoing
%% requests, and runs until the full set of request headers
%% is received. It is not reset.
%%
%% After that point we use the idle_timeout. We continue using
%% the idle_timeout if pipelined requests come in: we are doing
%% work and just want to ensure the socket is not half-closed.
%% We continue using the idle_timeout up until there is no
%% ongoing request. This includes requests that were processed
%% and for which we only want to skip the body. Once the body
%% has been read fully we can go back to request_timeout. The
%% idle_timeout is reset every time we receive data and,
%% optionally, every time we send data.

%% We do not set idle_timeout if there are no active streams,
%% unless when we are skipping a body.
set_timeout(State=#state{stream=undefined, in_state=InState}, idle_timeout)
		when InState =:= ps_next_request;
			element(1, InState) =:= ps_request_line;
			element(1, InState) =:= ps_header ->
	State;
%% Otherwise we can set the timeout.
%% @todo Don't do this so often, use a strategy similar to Websocket/H2 if possible.
set_timeout(State0=#state{opts=Opts, overriden_opts=Override}, Name) ->
	State = cancel_timeout(State0),
	Default = case Name of
		request_timeout -> 5000;
		idle_timeout -> 60000
	end,
	Timeout = case Override of
		%% The timeout may have been overriden for the current stream.
		#{Name := Timeout0} -> Timeout0;
		_ -> maps:get(Name, Opts, Default)
	end,
	TimerRef = case Timeout of
		infinity -> undefined;
		Timeout -> erlang:start_timer(Timeout, self(), Name)
	end,
	State#state{timer=TimerRef}.

maybe_reset_idle_timeout(State=#state{opts=Opts}) ->
	case maps:get(reset_idle_timeout_on_send, Opts, false) of
		true ->
			set_timeout(State, idle_timeout);
		false ->
			State
	end.

cancel_timeout(State=#state{timer=TimerRef}) ->
	ok = case TimerRef of
		undefined ->
			ok;
		_ ->
			%% Do a synchronous cancel and remove the message if any
			%% to avoid receiving stray messages.
			_ = erlang:cancel_timer(TimerRef, [{async, false}, {info, false}]),
			receive
				{timeout, TimerRef, _} -> ok
			after 0 ->
				ok
			end
	end,
	State#state{timer=undefined}.

-spec timeout(_, _) -> no_return().

timeout(State=#state{in_state=#ps_request_line{}}, request_timeout) ->
	terminate(State, {connection_error, timeout,
		'No request-line received before timeout.'});
timeout(State=#state{in_state=#ps_header{}}, request_timeout) ->
	error_terminate(408, State, {connection_error, timeout,
		'Request headers not received before timeout.'});
timeout(State, idle_timeout) ->
	terminate(State, {connection_error, timeout,
		'Connection idle longer than configuration allows.'}).

%% Empty buffer stays active so tcp_closed/ssl_closed still arrive.
parse(<<>>, State) ->
	before_loop(State#state{buffer= <<>>});
%% Do not process requests that come in after the last request
%% and discard the buffer if any to save memory.
parse(_, State=#state{in_streamid=InStreamID, in_state=InState,
		last_streamid=LastStreamID}) when InStreamID > LastStreamID,
		(InState =:= ps_next_request) orelse (element(1, InState) =:= ps_request_line) ->
	before_loop(State#state{buffer= <<>>});
%% Delay parsing pipelined requests until current stream stops.
parse(Buffer, State=#state{in_state=ps_next_request, stream=#stream{}}) ->
	before_loop(passive(State#state{buffer=Buffer}));
parse(Buffer, State=#state{in_state=ps_next_request, stream=undefined}) ->
	next_request(State#state{buffer=Buffer});
%% Repeated keepalive requests are often byte-identical. Reuse the
%% parsed req instead of walking the request line and headers again.
parse(Buffer, State=#state{in_state=#ps_request_line{},
		req_cache={Buffer, Req0}, in_streamid=StreamID}) ->
	after_parse({request, Req0#{streamid => StreamID},
		State#state{in_streamid=StreamID + 1,
			in_state=ps_next_request, buffer= <<>>}});
parse(Buffer, State=#state{in_state=#ps_request_line{empty_lines=EmptyLines}}) ->
	case parse_request(Buffer, State, EmptyLines) of
		{request, Req, State2=#state{buffer= <<>>, in_state=ps_next_request}}
				when byte_size(Buffer) =< 8192 ->
			after_parse({request, Req, State2#state{
				req_cache={binary:copy(Buffer), Req}}});
		Other ->
			after_parse(Other)
	end;
parse(Buffer, State=#state{in_state=PS=#ps_header{
		headers=Headers, num_headers=Num, name=undefined}}) ->
	after_parse(parse_header(Buffer,
		State#state{in_state=PS#ps_header{headers=undefined}},
		Headers, Num));
parse(Buffer, State=#state{in_state=PS=#ps_header{
		headers=Headers, num_headers=Num, name=Name}}) ->
	after_parse(parse_hd_before_value(Buffer,
		State#state{in_state=PS#ps_header{headers=undefined, name=undefined}},
		Headers, Num, Name));
parse(Buffer, State=#state{in_state=#ps_body{}}) ->
	after_parse(parse_body(Buffer, State));
parse(Buffer, State=#state{in_state=#ps_trailer{}}) ->
	after_parse(parse_trailer(Buffer, State)).

after_parse({request, Req=#{streamid := StreamID, method := Method,
		headers := Headers, version := Version},
		State0=#state{opts=Opts, buffer=Buffer, stream=undefined}}) ->
	try cowboy_stream:init(StreamID, Req, Opts) of
		{Commands, StreamState} ->
			Flow = maps:get(initial_stream_flow_size, Opts, 65535),
			TE = maps:get(<<"te">>, Headers, undefined),
			Stream = #stream{id=StreamID, state=StreamState,
				method=Method, version=Version, te=TE},
			State1 = State0#state{stream=Stream, flow=Flow},
			State = set_timeout(State1, idle_timeout),
			parse(Buffer, commands(State, Commands))
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(init,
			[StreamID, Req, Opts],
			Class, Exception, Stacktrace), Opts),
		%% We do not reset the idle timeout on send here
		%% because an error occurred in the application. While we
		%% are keeping the connection open for further requests we
		%% do not want to keep the connection up too long if no
		%% additional requests come in.
		early_error(500, State0, {internal_error, {Class, Exception},
			'Unhandled exception in cowboy_stream:init/3.'}, Req),
		parse(Buffer, State0)
	end;
after_parse({data, IsFin, Data, State0=#state{opts=Opts, buffer=Buffer,
		stream=Stream0=#stream{id=StreamID, state=StreamState0}}}) ->
	try cowboy_stream:data(StreamID, IsFin, Data, StreamState0) of
		{Commands, StreamState} ->
			Stream = Stream0#stream{state=StreamState},
			State1 = set_timeout(State0#state{stream=Stream}, idle_timeout),
			State = update_flow(IsFin, Data, State1),
			parse(Buffer, commands(State, Commands))
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(data,
			[StreamID, IsFin, Data, StreamState0],
			Class, Exception, Stacktrace), Opts),
		Reason = {internal_error, {Class, Exception},
			'Unhandled exception in cowboy_stream:data/4.'},
		terminate(stream_terminate(State0, Reason), Reason)
	end;
%% No corresponding stream. We must skip the body of the previous request
%% in order to process the next one.
after_parse({data, _, _, State=#state{buffer=Buffer}}) ->
	parse(Buffer, set_timeout(State, idle_timeout));
after_parse({more, State}) ->
	before_loop(set_timeout(State, idle_timeout)).

update_flow(fin, _, State) ->
	%% This function is only called after parsing, therefore we
	%% are expecting to be in active mode already.
	State#state{flow=infinity};
update_flow(nofin, Data, State0=#state{flow=Flow0}) ->
	Flow = Flow0 - byte_size(Data),
	State = State0#state{flow=Flow},
	if
		Flow0 > 0, Flow =< 0 ->
			passive(State);
		true ->
			State
	end.

%% Request-line.

-spec parse_request(Buffer, State, non_neg_integer())
	-> {request, cowboy_req:req(), State}
	| {more, State}
	when Buffer::binary(), State::#state{}.

%% Empty lines must be using \r\n.
parse_request(<< $\n, _/bits >>, State, _) ->
	error_terminate(400, State, {connection_error, protocol_error,
		'Empty lines between requests must use the CRLF line terminator. (RFC7230 3.5)'});
parse_request(<< $\s, _/bits >>, State, _) ->
	error_terminate(400, State, {connection_error, protocol_error,
		'The request-line must not begin with a space. (RFC7230 3.1.1, RFC7230 3.5)'});
%% We limit the length of the Request-line to MaxLength to avoid endlessly
%% reading from the socket and eventually crashing.
parse_request(Buffer, State=#state{opts=Opts, in_streamid=InStreamID}, EmptyLines) ->
	MaxLength = maps:get(max_request_line_length, Opts, 8000),
	MaxEmptyLines = maps:get(max_empty_lines, Opts, 5),
	case match_eol(Buffer, 0) of
		nomatch when byte_size(Buffer) > MaxLength ->
			error_terminate(414, State, {connection_error, limit_reached,
				'The request-line length is larger than configuration allows. (RFC7230 3.1.1)'});
		nomatch ->
			{more, State#state{buffer=Buffer, in_state=#ps_request_line{empty_lines=EmptyLines}}};
		error ->
			error_terminate(400, State, {connection_error, protocol_error,
				'The request-line must use the CRLF line terminator. (RFC7230 3.1.1, RFC7230 3.5)'});
		0 when EmptyLines =:= MaxEmptyLines ->
			error_terminate(400, State, {connection_error, limit_reached,
				'More empty lines were received than configuration allows. (RFC7230 3.5)'});
		0 ->
			<< _:16, Rest/bits >> = Buffer,
			parse_request(Rest, State, EmptyLines + 1);
		_ ->
			case Buffer of
				%% @todo * is only for server-wide OPTIONS request (RFC7230 5.3.4); tests
				<< "OPTIONS * ", Rest/bits >> ->
					parse_version(Rest, State, <<"OPTIONS">>, undefined, <<"*">>, <<>>);
				<<"CONNECT ", _/bits>> ->
					error_terminate(501, State, {connection_error, no_error,
						'The CONNECT method is currently not implemented. (RFC7231 4.3.6)'});
				<<"TRACE ", _/bits>> ->
					error_terminate(501, State, {connection_error, no_error,
						'The TRACE method is currently not implemented. (RFC7231 4.3.8)'});
				%% Accept direct HTTP/2 only at the beginning of the connection.
				<< "PRI * HTTP/2.0\r\n", _/bits >> when InStreamID =:= 1 ->
					case lists:member(http2, maps:get(protocols, Opts, [http2, http])) of
						true ->
							http2_upgrade(State, Buffer);
						false ->
							error_terminate(501, State, {connection_error, no_error,
								'Prior knowledge upgrade to HTTP/2 is disabled by configuration.'})
					end;
				_ ->
					parse_method(Buffer, State, <<>>,
						maps:get(max_method_length, Opts, 32))
			end
	end.

%% We look for CR or LF 7 bytes at a time using the SWAR technique.
%% We use 7 bytes to stay within small integer range on 64-bit
%% systems. When a word contains CR or LF we switch to scanning
%% byte by byte to find which one it is and where.
-define(EOL_LO, 16#01010101010101).
-define(EOL_HI, 16#80808080808080).
-define(EOL_LF, 16#0A0A0A0A0A0A0A).
-define(EOL_CR, 16#0D0D0D0D0D0D0D).

match_eol(<< W:56, Rest/bits >>, N)
		when (((((W bxor ?EOL_LF) - ?EOL_LO) band bnot (W bxor ?EOL_LF))
			bor (((W bxor ?EOL_CR) - ?EOL_LO) band bnot (W bxor ?EOL_CR)))
			band ?EOL_HI) =:= 0 ->
	match_eol(Rest, N + 7);
match_eol(Buffer, N) ->
	match_eol_byte(Buffer, N).

match_eol_byte(<< $\r, $\n, _/bits >>, N) ->
	N;
match_eol_byte(<< $\r, _, _/bits >>, _) ->
	error;
match_eol_byte(<< $\n, _/bits >>, _) ->
	error;
match_eol_byte(<< _, Rest/bits >>, N) ->
	match_eol_byte(Rest, N + 1);
match_eol_byte(_, _) ->
	nomatch.

parse_method(_, State, _, 0) ->
	error_terminate(501, State, {connection_error, limit_reached,
		'The method name is longer than configuration allows. (RFC7230 3.1.1)'});
parse_method(<< C, Rest/bits >>, State, SoFar, Remaining) ->
	case C of
		$\r -> error_terminate(400, State, {connection_error, protocol_error,
			'The method name must not be followed with a line break. (RFC7230 3.1.1)'});
		$\s -> parse_uri(Rest, State, SoFar);
		_ when ?IS_TOKEN(C) -> parse_method(Rest, State, << SoFar/binary, C >>, Remaining - 1);
		_ -> error_terminate(400, State, {connection_error, protocol_error,
			'The method name must contain only valid token characters. (RFC7230 3.1.1)'})
	end.

parse_uri(<< H, T, T, P, "://", Rest/bits >>, State, Method)
		when H =:= $h orelse H =:= $H, T =:= $t orelse T =:= $T;
			P =:= $p orelse P =:= $P ->
	parse_uri_authority(Rest, State, Method);
parse_uri(<< H, T, T, P, S, "://", Rest/bits >>, State, Method)
		when H =:= $h orelse H =:= $H, T =:= $t orelse T =:= $T;
			P =:= $p orelse P =:= $P; S =:= $s orelse S =:= $S ->
	parse_uri_authority(Rest, State, Method);
parse_uri(<< $/, Rest/bits >>, State, Method) ->
	parse_uri_path(Rest, State, Method, undefined, <<$/>>);
parse_uri(_, State, _) ->
	error_terminate(400, State, {connection_error, protocol_error,
		'Invalid request-line or request-target. (RFC7230 3.1.1, RFC7230 5.3)'}).

parse_uri_authority(Rest, State=#state{opts=Opts}, Method) ->
	parse_uri_authority(Rest, State, Method, <<>>,
		maps:get(max_authority_length, Opts, 255)).

parse_uri_authority(<<C, Rest/bits>>, State, Method, SoFar, Remaining) ->
	case C of
		$\r ->
			error_terminate(400, State, {connection_error, protocol_error,
				'The request-target must not be followed by a line break. (RFC7230 3.1.1)'});
		$@ ->
			error_terminate(400, State, {connection_error, protocol_error,
				'Absolute URIs must not include a userinfo component. (RFC7230 2.7.1)'});
		$# ->
			error_terminate(400, State, {connection_error, protocol_error,
				'The request-target must not include a fragment component. (RFC9110 4.1, RFC9112 3.2)'});
		C when SoFar =:= <<>> andalso
				((C =:= $/) orelse (C =:= $\s) orelse (C =:= $?) orelse (C =:= $:)) ->
			error_terminate(400, State, {connection_error, protocol_error,
				'Absolute URIs must include a non-empty host component. (RFC7230 2.7.1)'});
		$/ -> parse_uri_path(Rest, State, Method, SoFar, <<"/">>);
		$\s -> parse_version(Rest, State, Method, SoFar, <<"/">>, <<>>);
		$? -> parse_uri_query(Rest, State, Method, SoFar, <<"/">>, <<>>);
		C when Remaining > 0 ->
			parse_uri_authority(Rest, State, Method, <<SoFar/binary, C>>, Remaining - 1);
		_ ->
			error_terminate(414, State, {connection_error, limit_reached,
				'The authority component of the absolute URI is longer than configuration allows. (RFC7230 2.7.1)'})
	end.

parse_uri_path(<<C, Rest/bits>>, State, Method, Authority, SoFar) ->
	case C of
		$\s -> parse_version(Rest, State, Method, Authority, SoFar, <<>>);
		$? -> parse_uri_query(Rest, State, Method, Authority, SoFar, <<>>);
		_ when ?IS_PCHAR(C); C =:= $/ ->
			parse_uri_path(Rest, State, Method, Authority, <<SoFar/binary, C>>);
		_ -> error_terminate(400, State, {connection_error, protocol_error,
			'The request-target contains invalid characters. (RFC9110 4.1, RFC3986 3.3)'})
	end.

parse_uri_query(<<C, Rest/bits>>, State, M, A, P, SoFar) ->
	case C of
		$\s -> parse_version(Rest, State, M, A, P, SoFar);
		_ when ?IS_QUERY(C) ->
			parse_uri_query(Rest, State, M, A, P, <<SoFar/binary, C>>);
		_ -> error_terminate(400, State, {connection_error, protocol_error,
			'The request-target contains invalid characters. (RFC9110 4.1, RFC3986 3.4)'})
	end.

parse_version(<< "HTTP/1.1\r\n", Rest/bits >>, State, M, A, P, Q) ->
	before_parse_headers(Rest, State, M, A, P, Q, 'HTTP/1.1');
parse_version(<< "HTTP/1.0\r\n", Rest/bits >>, State, M, A, P, Q) ->
	before_parse_headers(Rest, State, M, A, P, Q, 'HTTP/1.0');
parse_version(<< "HTTP/1.", _, C, _/bits >>, State, _, _, _, _) when C =:= $\s; C =:= $\t ->
	error_terminate(400, State, {connection_error, protocol_error,
		'Whitespace is not allowed after the HTTP version. (RFC7230 3.1.1)'});
parse_version(<< C, _/bits >>, State, _, _, _, _) when C =:= $\s; C =:= $\t ->
	error_terminate(400, State, {connection_error, protocol_error,
		'The separator between request target and version must be a single SP. (RFC7230 3.1.1)'});
parse_version(_, State, _, _, _, _) ->
	error_terminate(505, State, {connection_error, protocol_error,
		'Unsupported HTTP version. (RFC7230 2.6)'}).

before_parse_headers(Rest, State, M, A, P, Q, V) ->
	parse_header(Rest, State#state{in_state=#ps_header{
		method=M, authority=A, path=P, qs=Q, version=V}}, [], 0).

%% Headers.

parse_header(<< $\n, _/bits >>, State=#state{in_state=PS}, Headers, Num) ->
	error_terminate(400, State#state{in_state=PS#ps_header{
			headers=Headers, num_headers=Num}},
		{connection_error, protocol_error,
			'Header lines must use the CRLF line terminator. (RFC7230 3.2, RFC7230 3.5)'});
%% We need two or more bytes in the buffer to continue.
parse_header(Rest, State=#state{in_state=PS}, Headers, Num) when byte_size(Rest) < 2 ->
	{more, State#state{buffer=Rest, in_state=PS#ps_header{
		headers=Headers, num_headers=Num}}};
parse_header(<< $\r, $\n, Rest/bits >>, S, Headers, _) ->
	request(Rest, S, build_headers(Headers));
parse_header(Buffer, State=#state{opts=Opts, in_state=PS}, Headers, Num) ->
	MaxHeaders = maps:get(max_headers, Opts, 100),
	if
		Num >= MaxHeaders ->
			error_terminate(431, State#state{in_state=PS#ps_header{
					headers=Headers, num_headers=Num}},
				{connection_error, limit_reached,
					'The number of headers is larger than configuration allows. (RFC7230 3.2.5, RFC6585 5)'});
		true ->
			parse_header_colon(Buffer, State, Headers, Num)
	end.

parse_header_colon(Buffer, State=#state{opts=Opts, in_state=PS}, Headers, Num) ->
	MaxLength = maps:get(max_header_name_length, Opts, 64),
	case match_colon(Buffer, 0) of
		nomatch when byte_size(Buffer) > MaxLength ->
			error_terminate(431, State#state{in_state=PS#ps_header{
					headers=Headers, num_headers=Num}},
				{connection_error, limit_reached,
					'A header name is larger than configuration allows. (RFC7230 3.2.5, RFC6585 5)'});
		nomatch ->
			case match_eol(Buffer, 0) of
				nomatch ->
					{more, State#state{buffer=Buffer, in_state=PS#ps_header{
						headers=Headers, num_headers=Num}}};
				error ->
					error_terminate(400, State#state{in_state=PS#ps_header{
							headers=Headers, num_headers=Num}},
						{connection_error, protocol_error,
							'Header lines must use the CRLF line terminator. (RFC7230 3.2, RFC7230 3.5)'});
				_ ->
					error_terminate(400, State#state{in_state=PS#ps_header{
							headers=Headers, num_headers=Num}},
						{connection_error, protocol_error,
							'A header line is missing a colon separator. (RFC7230 3.2.4)'})
			end;
		%% Already-lowercase names are taken from the buffer. Any other
		%% name keeps the byte loop so it is lowercased or rejected.
		Len when Len > 0 ->
			case fast_hd_name(Buffer, Len) of
				nomatch ->
					parse_hd_name(Buffer, State, Headers, Num, <<>>);
				Name ->
					<< _:Len/binary, $:, Rest/bits >> = Buffer,
					parse_hd_before_value(Rest, State, Headers, Num, Name)
			end;
		_ ->
			parse_hd_name(Buffer, State, Headers, Num, <<>>)
	end.

match_colon(<< $:, _/bits >>, N) ->
	N;
match_colon(<< _, Rest/bits >>, N) ->
	match_colon(Rest, N + 1);
match_colon(_, _) ->
	nomatch.

fast_hd_name(Buffer, Len) ->
	<< Name:Len/binary, _/bits >> = Buffer,
	case is_lowercase_token(Name) of
		true -> maybe_copy(Name);
		false -> nomatch
	end.

is_lowercase_token(<< C, Rest/bits >>) when ?IS_LTOKEN(C) ->
	is_lowercase_token(Rest);
is_lowercase_token(<<>>) ->
	true;
is_lowercase_token(_) ->
	false.

parse_hd_name(<< $:, Rest/bits >>, State, H, Num, SoFar) when SoFar =/= <<>> ->
	parse_hd_before_value(Rest, State, H, Num, SoFar);
parse_hd_name(<< C, _/bits >>, State=#state{in_state=PS}, H, Num, <<>>) when ?IS_WS(C) ->
	error_terminate(400, State#state{in_state=PS#ps_header{headers=H, num_headers=Num}},
		{connection_error, protocol_error,
			'Whitespace is not allowed before the header name. (RFC7230 3.2)'});
parse_hd_name(<< C, _/bits >>, State=#state{in_state=PS}, H, Num, _) when ?IS_WS(C) ->
	error_terminate(400, State#state{in_state=PS#ps_header{headers=H, num_headers=Num}},
		{connection_error, protocol_error,
			'Whitespace is not allowed between the header name and the colon. (RFC7230 3.2.4)'});
parse_hd_name(<< C, _/bits >>, State=#state{in_state=PS}, H, Num, _)
		when C =:= $\r; C =:= $\n ->
	error_terminate(400, State#state{in_state=PS#ps_header{headers=H, num_headers=Num}},
		{connection_error, protocol_error,
			'A header line is missing a colon separator. (RFC7230 3.2.4)'});
parse_hd_name(<< $\0, _/bits >>, State=#state{in_state=PS}, H, Num, _) ->
	error_terminate(400, State#state{in_state=PS#ps_header{headers=H, num_headers=Num}},
		{connection_error, protocol_error,
			'NUL byte is not allowed in header name. (RFC9110 5.5)'});
parse_hd_name(<< C, Rest/bits >>, State, H, Num, SoFar) when ?IS_TOKEN(C) ->
	?LOWER(parse_hd_name, Rest, State, H, Num, SoFar);
parse_hd_name(_, State=#state{in_state=PS}, H, Num, _) ->
	error_terminate(400, State#state{in_state=PS#ps_header{headers=H, num_headers=Num}},
		{connection_error, protocol_error,
			'The header name must contain only valid token characters. (RFC9110 5.1)'}).

parse_hd_before_value(<< $\s, Rest/bits >>, S, H, Num, N) ->
	parse_hd_before_value(Rest, S, H, Num, N);
parse_hd_before_value(<< $\t, Rest/bits >>, S, H, Num, N) ->
	parse_hd_before_value(Rest, S, H, Num, N);
parse_hd_before_value(Buffer, State=#state{opts=Opts, in_state=PS}, H, Num, N) ->
	MaxLength = max_header_value_length(N, Opts),
	case match_eol(Buffer, 0) of
		nomatch when byte_size(Buffer) > MaxLength ->
			error_terminate(431, State#state{in_state=PS#ps_header{headers=H, num_headers=Num}},
				{connection_error, limit_reached,
					'A header value is larger than configuration allows. (RFC7230 3.2.5, RFC6585 5)'});
		nomatch ->
			{more, State#state{buffer=Buffer, in_state=PS#ps_header{
				headers=H, num_headers=Num, name=N}}};
		error ->
			error_terminate(400, State#state{in_state=PS#ps_header{headers=H, num_headers=Num}},
				{connection_error, protocol_error,
					'Header lines must use the CRLF line terminator. (RFC7230 3.2, RFC7230 3.5)'});
		Len ->
			parse_hd_value(Buffer, State, H, Num, N, Len)
	end.

max_header_value_length(<<"authorization">>, #{max_authorization_header_value_length := Max}) ->
	Max;
max_header_value_length(<<"cookie">>, #{max_cookie_header_value_length := Max}) ->
	Max;
%% Stop early when possible. But because the max header value length
%% is a soft limit we may not catch a long host value here. We will
%% check the host length again later.
max_header_value_length(<<"host">>, Opts) ->
	maps:get(max_authority_length, Opts, 255);
max_header_value_length(_, #{max_header_value_length := Max}) ->
	Max;
max_header_value_length(_, _) ->
	4096.

%% The value was already delimited by match_eol/2. We validate
%% its characters in place and then take it from the buffer.
parse_hd_value(Buffer, S=#state{in_state=PS}, Headers0, Num, Name, Len) ->
	<< Value0:Len/binary, $\r, $\n, Rest/bits >> = Buffer,
	case is_hd_value(Value0) of
		true ->
			Value = maybe_copy(clean_value_ws_end(Value0, Len - 1)),
			%% Newest first. build_headers/1 joins duplicates in arrival order.
			parse_header(Rest, S, [{Name, Value}|Headers0], Num + 1);
		false ->
			error_terminate(400, S#state{in_state=PS#ps_header{headers=Headers0, num_headers=Num}},
				{connection_error, protocol_error,
					'An invalid header value was detected. (RFC9110 5.5)'})
	end.

%% Skip seven bytes when none of them is lower than 0x20 or
%% equal to 0x7F. Seven is the widest load that stays a small
%% integer. Otherwise check byte by byte. Only an HTAB is allowed
%% among those bytes, so we go back to words after one.
-define(HD_LO, 16#01010101010101).
-define(HD_HI, 16#80808080808080).
-define(HD_SP, 16#20202020202020).
-define(HD_DEL, 16#7F7F7F7F7F7F7F).

is_hd_value(<< W:56, Rest/bits >>)
		when (((W - ?HD_SP) band bnot W)
			bor (((W bxor ?HD_DEL) - ?HD_LO) band bnot (W bxor ?HD_DEL)))
			band ?HD_HI =:= 0 ->
	is_hd_value(Rest);
is_hd_value(Bin) ->
	is_hd_value_byte(Bin).

is_hd_value_byte(<< $\t, Rest/bits >>) ->
	is_hd_value(Rest);
is_hd_value_byte(<< C, Rest/bits >>) when ?IS_VCHAR_OBS(C) ->
	is_hd_value_byte(Rest);
is_hd_value_byte(<<>>) ->
	true;
is_hd_value_byte(_) ->
	false.

%% Values taken from the buffer must not keep it alive after
%% parsing. The VM already copies matched binaries of 64 bytes
%% or less into heap binaries; larger ones are copied here.
maybe_copy(Bin) when byte_size(Bin) =< 64 ->
	Bin;
maybe_copy(Bin) ->
	binary:copy(Bin).

clean_value_ws_end(_, -1) ->
	<<>>;
clean_value_ws_end(Value, N) ->
	case binary:at(Value, N) of
		$\s -> clean_value_ws_end(Value, N - 1);
		$\t -> clean_value_ws_end(Value, N - 1);
		_ ->
			S = N + 1,
			<< Value2:S/binary, _/bits >> = Value,
			Value2
	end.

-ifdef(TEST).
clean_value_ws_end_test_() ->
	Tests = [
		{<<>>, <<>>},
		{<<"     ">>, <<>>},
		{<<"text/*;q=0.3, text/html;q=0.7, text/html;level=1, "
			"text/html;level=2;q=0.4, */*;q=0.5   \t   \t    ">>,
			<<"text/*;q=0.3, text/html;q=0.7, text/html;level=1, "
				"text/html;level=2;q=0.4, */*;q=0.5">>}
	],
	[{V, fun() -> R = clean_value_ws_end(V, byte_size(V) - 1) end} || {V, R} <- Tests].
-endif.

%% The field list is newest-first. Unique names become a map in one
%% step. Duplicates are joined in arrival order: cookie with "; ",
%% every other field with ", ".
build_headers(undefined) ->
	#{};
build_headers(Headers) when is_map(Headers) ->
	Headers;
build_headers(List) ->
	Map = maps:from_list(List),
	case map_size(Map) =:= length(List) of
		true ->
			Map;
		false ->
			join_headers(lists:reverse(List), #{})
	end.

join_headers([], Acc) ->
	Acc;
join_headers([{Name, Value}|Tail], Acc) ->
	Acc1 = case Acc of
		%% The cookie header does not use proper HTTP header lists.
		#{Name := Value1} when Name =:= <<"cookie">> ->
			Acc#{Name => << Value1/binary, "; ", Value/binary >>};
		#{Name := Value1} ->
			Acc#{Name => << Value1/binary, ", ", Value/binary >>};
		_ ->
			Acc#{Name => Value}
	end,
	join_headers(Tail, Acc1).

request(Buffer, State=#state{transport=Transport,
		in_state=PS=#ps_header{authority=Authority, version=Version}}, Headers) ->
	case maps:get(<<"host">>, Headers, undefined) of
		undefined when Version =:= 'HTTP/1.1' ->
			%% @todo Might want to not close the connection on this and next one.
			error_terminate(400, State#state{in_state=PS#ps_header{headers=Headers}},
				{stream_error, protocol_error,
					'HTTP/1.1 requests must include a host header. (RFC7230 5.4)'});
		undefined ->
			request_parse_connection(Buffer, State, Headers, <<>>,
				default_port(Transport:secure()));
		%% @todo When CONNECT requests come in we need to ignore the RawHost
		%% and instead use the Authority as the source of host.
		RawHost when Authority =:= undefined; Authority =:= RawHost ->
			request_parse_host(Buffer, State, Headers, RawHost);
		%% RFC7230 does not explicitly ask us to reject requests
		%% that have a different authority component and host header.
		%% However it DOES ask clients to set them to the same value,
		%% so we enforce that.
		_ ->
			error_terminate(400, State#state{in_state=PS#ps_header{headers=Headers}},
				{stream_error, protocol_error,
					'The host header is different than the absolute-form authority component. (RFC7230 5.4)'})
	end.

request_parse_host(Buffer, State=#state{opts=Opts}, Headers, RawHost) ->
	case byte_size(RawHost) > maps:get(max_authority_length, Opts, 255) of
		true ->
			error_terminate(414, State, {connection_error, limit_reached,
				'The host header is longer than configuration allows. (RFC7230 2.7.1, RFC7230 5.4)'});
		false ->
			request_parse_host1(Buffer, State, Headers, RawHost)
	end.

request_parse_host1(Buffer, State=#state{transport=Transport, in_state=PS}, Headers, RawHost) ->
	try cow_http_hd:parse_host(RawHost) of
		{Host, undefined} ->
			request_parse_connection(Buffer, State, Headers, Host,
				default_port(Transport:secure()));
		{Host, Port} ->
			request_parse_connection(Buffer, State, Headers, Host, Port)
	catch _:_ ->
		error_terminate(400, State#state{in_state=PS#ps_header{headers=Headers}},
			{stream_error, protocol_error,
				'The host header is invalid. (RFC7230 5.4)'})
	end.

-spec default_port(boolean()) -> 80 | 443.

default_port(true) -> 443;
default_port(_) -> 80.

request_parse_connection(Buffer, State0=#state{in_streamid=StreamID,
		in_state=PS=#ps_header{version=Version}}, Headers, Host, Port) ->
	State = case maybe_req_close(State0, Headers, Version) of
		close ->
			State0#state{last_streamid=StreamID};
		keepalive ->
			State0;
		bad_connection_header ->
			error_terminate(400, State0#state{in_state=PS#ps_header{headers=Headers}},
				{connection_error, protocol_error,
					'The Connection header is invalid. (RFC7230 6.1)'})
	end,
	request(Buffer, State, Headers, Host, Port).

%% End of request parsing.

request(Buffer, State0=#state{ref=Ref, transport=Transport, peer=Peer, sock=Sock, cert=Cert,
		opts=Opts, proxy_header=ProxyHeader, in_streamid=StreamID, in_state=
			PS=#ps_header{method=Method, path=Path, qs=Qs, version=Version}},
		Headers, Host, Port) ->
	Scheme = case Transport:secure() of
		true -> <<"https">>;
		false -> <<"http">>
	end,
	{HasBody, BodyLength, TDecodeFun, TDecodeState} = case Headers of
		#{<<"transfer-encoding">> := _, <<"content-length">> := _} ->
			error_terminate(400, State0#state{in_state=PS#ps_header{headers=Headers}},
				{stream_error, protocol_error,
					'The request had both transfer-encoding and content-length headers. (RFC7230 3.3.3)'});
		#{<<"transfer-encoding">> := TransferEncoding0} ->
			try cow_http_hd:parse_transfer_encoding(TransferEncoding0) of
				[<<"chunked">>] ->
					{true, undefined, fun cow_http_te:stream_chunked/2, {0, 0}};
				_ ->
					error_terminate(400, State0#state{in_state=PS#ps_header{headers=Headers}},
						{stream_error, protocol_error,
							'Cowboy only supports transfer-encoding: chunked. (RFC7230 3.3.1)'})
			catch _:_ ->
				error_terminate(400, State0#state{in_state=PS#ps_header{headers=Headers}},
					{stream_error, protocol_error,
						'The transfer-encoding header is invalid. (RFC7230 3.3.1)'})
			end;
		#{<<"content-length">> := <<"0">>} ->
			{false, 0, undefined, undefined};
		#{<<"content-length">> := BinLength} ->
			Length = try
				cow_http_hd:parse_content_length(BinLength)
			catch _:_ ->
				error_terminate(400, State0#state{in_state=PS#ps_header{headers=Headers}},
					{stream_error, protocol_error,
						'The content-length header is invalid. (RFC7230 3.3.2)'})
			end,
			{true, Length, fun cow_http_te:stream_identity/2, {0, Length}};
		_ ->
			{false, 0, undefined, undefined}
	end,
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
		version => Version,
		%% We are transparently taking care of transfer-encodings so
		%% the user code has no need to know about it.
		headers => maps:remove(<<"transfer-encoding">>, Headers),
		has_body => HasBody,
		body_length => BodyLength
	},
	%% We add the PROXY header information if any.
	Req = case ProxyHeader of
		undefined -> Req0;
		_ -> Req0#{proxy_header => ProxyHeader}
	end,
	Secure = Transport:secure(),
	case is_http2_upgrade(Headers, Version, Opts) of
		{true, HTTP2Settings} when Secure =:= true; HasBody =:= false ->
			%% We save the headers in case the upgrade will fail
			%% and we need to pass them to cowboy_stream:early_error.
			http2_upgrade(State0#state{in_state=PS#ps_header{headers=Headers}},
				Buffer, HTTP2Settings, Req);
		_ ->
			State = case HasBody of
				true ->
					%% The header packet must be ACKed or Nagle holds the body.
					maybe_quickack(State0#state.transport, State0#state.socket),
					State0#state{in_state=#ps_body{
						length = BodyLength,
						transfer_decode_fun = TDecodeFun,
						transfer_decode_state = TDecodeState
					}};
				false ->
					State0#state{in_streamid=StreamID + 1, in_state=ps_next_request}
			end,
			{request, Req, State#state{buffer=Buffer}}
	end.

%% HTTP/2 upgrade.

is_http2_upgrade(#{<<"connection">> := Conn, <<"upgrade">> := Upgrade,
		<<"http2-settings">> := HTTP2Settings}, 'HTTP/1.1', Opts) ->
	Conns = cow_http_hd:parse_connection(Conn),
	case lists:member(<<"upgrade">>, Conns)
			andalso lists:member(<<"http2-settings">>, Conns)
			andalso lists:member(http2, maps:get(protocols, Opts, [http2, http])) of
		true ->
			try cow_http_hd:parse_upgrade(Upgrade) of
				Protocols ->
					case lists:member(<<"h2c">>, Protocols) of
						true ->
							{true, HTTP2Settings};
						false ->
							false
					end
			catch _:_ ->
				false
			end;
		_ ->
			false
	end;
is_http2_upgrade(_, _, _) ->
	false.

%% Prior knowledge upgrade, without an HTTP/1.1 request.
http2_upgrade(State=#state{parent=Parent, ref=Ref, socket=Socket, transport=Transport,
		proxy_header=ProxyHeader, peer=Peer, sock=Sock, cert=Cert}, Buffer) ->
	case Transport:secure() of
		false ->
			_ = cancel_timeout(State),
			cowboy_http2:init(Parent, Ref, Socket, Transport, ProxyHeader,
				opts_for_upgrade(State), Peer, Sock, Cert, Buffer);
		true ->
			error_terminate(400, State, {connection_error, protocol_error,
				'Clients that support HTTP/2 over TLS MUST use ALPN. (RFC7540 3.4)'})
	end.

%% Upgrade via an HTTP/1.1 request.
http2_upgrade(State=#state{parent=Parent, ref=Ref, socket=Socket, transport=Transport,
		proxy_header=ProxyHeader, peer=Peer, sock=Sock, cert=Cert},
		Buffer, HTTP2Settings, Req) ->
	case Transport:secure() of
		false ->
			try cow_http_hd:parse_http2_settings(HTTP2Settings) of
				Settings ->
					_ = cancel_timeout(State),
					cowboy_http2:init(Parent, Ref, Socket, Transport, ProxyHeader,
						opts_for_upgrade(State), Peer, Sock, Cert, Buffer, Settings, Req)
			catch _:_ ->
				error_terminate(400, State, {connection_error, protocol_error,
					'The HTTP2-Settings header must contain a base64 SETTINGS payload. (RFC7540 3.2, RFC7540 3.2.1)'})
			end;
		true ->
			error_terminate(400, State, {connection_error, protocol_error,
				'Clients that support HTTP/2 over TLS MUST use ALPN. (RFC7540 3.4)'})
	end.

opts_for_upgrade(#state{opts=Opts, dynamic_buffer_size=false}) ->
	Opts;
opts_for_upgrade(#state{opts=Opts, dynamic_buffer_size=Size,
		dynamic_buffer_moving_average=MovingAvg}) ->
	Opts#{
		dynamic_buffer_initial_average => MovingAvg,
		dynamic_buffer_initial_size => Size
	}.

%% Request body parsing.

parse_body(Buffer, State=#state{in_streamid=StreamID, in_state=
		PS=#ps_body{received=Received, transfer_decode_fun=TDecode,
			transfer_decode_state=TState0}}) ->
	try TDecode(Buffer, TState0) of
		more ->
			{more, State#state{buffer=Buffer}};
		{more, Data, TState} ->
			{data, nofin, Data, State#state{buffer= <<>>,
				in_state=PS#ps_body{received=Received + byte_size(Data),
					transfer_decode_state=TState}}};
		{more, Data, _Length, TState} when is_integer(_Length) ->
			{data, nofin, Data, State#state{buffer= <<>>,
				in_state=PS#ps_body{received=Received + byte_size(Data),
					transfer_decode_state=TState}}};
		{more, Data, Rest, TState} ->
			{data, nofin, Data, State#state{buffer=Rest,
				in_state=PS#ps_body{received=Received + byte_size(Data),
					transfer_decode_state=TState}}};
		{done, no_trailers, Rest} ->
			{data, fin, <<>>, State#state{
				buffer=Rest,
				in_streamid=StreamID + 1,
				in_state=ps_next_request
			}};
		{done, trailers, Rest} ->
			{data, fin, <<>>, State#state{
				buffer=Rest,
				in_state=#ps_trailer{}
			}};
		{done, Data, no_trailers, Rest} ->
			{data, fin, Data, State#state{
				buffer=Rest,
				in_streamid=StreamID + 1,
				in_state=ps_next_request
			}};
		{done, Data, trailers, Rest} ->
			{data, fin, Data, State#state{
				buffer=Rest,
				in_state=#ps_trailer{}
			}}
	catch _:_ ->
		Reason = {connection_error, protocol_error,
			'Failure to decode the content. (RFC7230 4)'},
		terminate(stream_terminate(State, Reason), Reason)
	end.

%% Trailer field values.

%% @todo Proper trailers.
parse_trailer(Buffer, State=#state{in_streamid=StreamID, stream=Stream}) ->
	case binary:split(Buffer, <<"\r\n\r\n">>) of
		[_] when byte_size(Buffer) >= 4096 ->
			Reason = {connection_error, limit_reached,
				'Trailer field values larger than hard limit allows.'},
			case Stream of
				#stream{} ->
					terminate(stream_terminate(State, Reason), Reason);
				%% Stream already terminated.
				undefined ->
					terminate(State, Reason)
			end;
		[_] ->
			{more, State#state{buffer=Buffer}};
		[_, Rest] ->
			parse(Rest, State#state{
				in_streamid=StreamID + 1,
				in_state=ps_next_request
			})
	end.

%% Message handling.

down(State=#state{opts=Opts, children=Children0}, Pid, Msg) ->
	case cowboy_children:down(Children0, Pid) of
		%% The stream was terminated already.
		{ok, undefined, Children} ->
			State#state{children=Children};
		%% The stream is still running.
		{ok, StreamID, Children} ->
			info(State#state{children=Children}, StreamID, Msg);
		%% The process was unknown.
		error ->
			cowboy:log(warning, "Received EXIT signal ~p for unknown process ~p.~n",
				[Msg, Pid], Opts),
			State
	end.

info(State=#state{opts=Opts, stream=Stream0=#stream{id=StreamID, state=StreamState0}},
		StreamID, Msg) ->
	try cowboy_stream:info(StreamID, Msg, StreamState0) of
		{Commands, StreamState} ->
			Stream = Stream0#stream{state=StreamState},
			commands(State#state{stream=Stream}, Commands)
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(info,
			[StreamID, Msg, StreamState0],
			Class, Exception, Stacktrace), Opts),
		stream_terminate(State, {internal_error, {Class, Exception},
			'Unhandled exception in cowboy_stream:info/3.'})
	end;
info(State=#state{opts=Opts}, StreamID, Msg) ->
	cowboy:log(warning, "Received message ~p for unknown stream ~p.~n",
		[Msg, StreamID], Opts),
	State.

%% Commands.
%%
%% The order in which the commands are given matters. Cowboy may
%% stop processing commands after the 'stop' command or when an
%% error occurred, such as a socket error. Critical commands such
%% as 'spawn' should always be given first.

commands(State, []) ->
	State;
%% Supervise a child process.
commands(State=#state{stream=#stream{id=StreamID}, children=Children0},
		[{spawn, Pid, Shutdown}|Tail]) ->
	Children = cowboy_children:up(Children0, Pid, StreamID, Shutdown),
	commands(State#state{children=Children}, Tail);
%% Error handling.
commands(State, [Error = {internal_error, _, _}|Tail]) ->
	commands(stream_terminate(State, Error), Tail);
%% When we have finished reading the request body, do nothing.
commands(State=#state{flow=infinity}, [{flow, _}|Tail]) ->
	commands(State, Tail);
%% Read the request body.
commands(State0=#state{flow=Flow0}, [{flow, Size}|Tail]) ->
	%% We must read *at least* Size of data otherwise functions
	%% like cowboy_req:read_body/1,2 will wait indefinitely.
	Flow = if
		Flow0 < 0 -> Size;
		true -> Flow0 + Size
	end,
	%% Reenable active mode if necessary.
	State = if
		Flow0 =< 0, Flow > 0 ->
			active(State0);
		true ->
			State0
	end,
	commands(State#state{flow=Flow}, Tail);
%% Error responses are sent only if a response wasn't sent already.
commands(State=#state{out_state=wait},
		[{error_response, Status, Headers0, Body}|Tail]) ->
	%% We close the connection when the error response is 408, as it
	%% indicates a timeout and the RFC recommends that we stop here. (RFC7231 6.5.7)
	Headers = case Status of
		408 -> Headers0#{<<"connection">> => <<"close">>};
		<<"408", _/bits>> -> Headers0#{<<"connection">> => <<"close">>};
		_ -> Headers0
	end,
	commands(State, [{response, Status, Headers, Body}|Tail]);
commands(State, [{error_response, _, _, _}|Tail]) ->
	commands(State, Tail);
%% Send an informational response.
commands(State0=#state{socket=Socket, transport=Transport, out_state=wait,
		stream=#stream{version=Version}},
		[{inform, StatusCode, Headers0}|Tail]) ->
	Headers = case maybe_invalid_response_headers(Headers0, State0) of
		error_terminate ->
			Reason = {internal_error, invalid_response_header,
				'An invalid response header was detected in an informational response.'},
			terminate(stream_terminate(State0, Reason), Reason);
		{ok, Headers1} ->
			Headers1
	end,
	case validate_response_status(StatusCode) of
		ok -> ok;
		error ->
			StatusReason = {internal_error, invalid_response_status,
				'An invalid response status was detected.'},
			terminate(stream_terminate(State0, StatusReason), StatusReason)
	end,
	_ = case Version of
		'HTTP/1.1' ->
			ok = maybe_socket_error(State0, Transport:send(Socket,
				cow_http:response(StatusCode, 'HTTP/1.1', headers_to_list(Headers))));
		%% Do not send informational responses to HTTP/1.0 clients. (RFC7231 6.2)
		'HTTP/1.0' ->
			ok
	end,
	State = maybe_reset_idle_timeout(State0),
	commands(State, Tail);
%% Send a full response.
%%
%% @todo Kill the stream if it sent a response when one has already been sent.
%% @todo Keep IsFin in the state.
%% @todo Same two things above apply to DATA, possibly promise too.
commands(State0=#state{socket=Socket, transport=Transport, out_state=wait},
		[{response, StatusCode, Headers0, Body}|Tail]) ->
	Headers1 = case maybe_invalid_response_headers(Headers0, State0) of
		error_terminate ->
			Reason = {internal_error, invalid_response_header,
				'An invalid response header was detected.'},
			terminate(stream_terminate(State0, Reason), Reason);
		{ok, Headers2} ->
			Headers2
	end,
	case validate_response_status(StatusCode) of
		ok -> ok;
		error ->
			StatusReason = {internal_error, invalid_response_status,
				'An invalid response status was detected.'},
			terminate(stream_terminate(State0, StatusReason), StatusReason)
	end,
	{State1, Headers} = connection(State0, Headers1),
	State2 = State1#state{out_state=done},
	%% @todo Ensure content-length is set. 204 must never have content-length set.
	Response = cow_http:response(StatusCode, 'HTTP/1.1', headers_to_list(Headers)),
	%% @todo 204 and 304 responses must not include a response body. (RFC7230 3.3.1, RFC7230 3.3.2)
	case Body of
		{sendfile, _, _, _} ->
			ok = maybe_socket_error(State2, Transport:send(Socket, Response)),
			sendfile(State2, Body);
		_ ->
			ok = maybe_socket_error(State2, Transport:send(Socket, [Response, Body]))
	end,
	State = maybe_reset_idle_timeout(State2),
	commands(State, Tail);
%% Send response headers and initiate chunked encoding or streaming.
commands(State0=#state{socket=Socket, transport=Transport,
		opts=Opts, overriden_opts=Override, stream=Stream0},
		[{headers, StatusCode, HeadersIn}|Tail]) ->
	Headers0 = case maybe_invalid_response_headers(HeadersIn, State0) of
		error_terminate ->
			Reason = {internal_error, invalid_response_header,
				'An invalid response header was detected.'},
			terminate(stream_terminate(State0, Reason), Reason);
		{ok, Checked} ->
			Checked
	end,
	case validate_response_status(StatusCode) of
		ok -> ok;
		error ->
			StatusReason = {internal_error, invalid_response_status,
				'An invalid response status was detected.'},
			terminate(stream_terminate(State0, StatusReason), StatusReason)
	end,
	#stream{id=StreamID, method=Method, version=Version} = Stream0,
	Status = cow_http:status_to_integer(StatusCode),
	ContentLength = maps:get(<<"content-length">>, Headers0, undefined),
	%% Chunked transfer-encoding can be disabled on a per-request basis.
	Chunked = case Override of
		#{chunked := Chunked0} -> Chunked0;
		_ -> maps:get(chunked, Opts, true)
	end,
	{State1, Headers1} = case {Status, ContentLength, Version} of
		{204, _, 'HTTP/1.1'} ->
			{State0#state{out_state=done}, Headers0};
		{304, _, 'HTTP/1.1'} ->
			{State0#state{out_state=done}, Headers0};
		{_, undefined, 'HTTP/1.1'} when Chunked ->
			{State0#state{out_state=chunked}, Headers0#{<<"transfer-encoding">> => <<"chunked">>}};
		%% Responses to HEAD requests end at the header block.
		{_, undefined, _} when Method =:= <<"HEAD">> ->
			{State0, Headers0};
		%% Close the connection after streaming without content-length
		%% to all HTTP/1.0 clients and to HTTP/1.1 clients when chunked is disabled.
		{_, undefined, _} ->
			{State0#state{out_state=streaming, last_streamid=StreamID}, Headers0};
		%% Stream the response body without chunked transfer-encoding.
		_ ->
			ExpectedSize = cow_http_hd:parse_content_length(ContentLength),
			Stream = Stream0#stream{local_expected_size=ExpectedSize},
			{State0#state{out_state=streaming, stream=Stream}, Headers0}
	end,
	Headers2 = case stream_te(State1) of
		trailers -> Headers1;
		_ -> maps:remove(<<"trailer">>, Headers1)
	end,
	{State2, Headers} = connection(State1, Headers2),
	ok = maybe_socket_error(State2, Transport:send(Socket,
		cow_http:response(StatusCode, 'HTTP/1.1', headers_to_list(Headers)))),
	State3 = maybe_reset_idle_timeout(State2),
	%% Responses to HEAD requests end at the header block.
	State = case Method of
		<<"HEAD">> -> State3#state{out_state=done};
		_ -> State3
	end,
	commands(State, Tail);
%% Send a response body chunk.
%% @todo We need to kill the stream if it tries to send data before headers.
commands(State0=#state{socket=Socket, transport=Transport, stream=Stream0=#stream{method=Method}, out_state=OutState},
		[{data, IsFin, Data}|Tail]) ->
	%% Do not send anything when the user asks to send an empty
	%% data frame, as that would break the protocol.
	Size = case Data of
		{sendfile, _, B, _} -> B;
		_ -> iolist_size(Data)
	end,
	%% Depending on the current state we may need to send nothing,
	%% the last chunk, chunked data with/without the last chunk,
	%% or just the data as-is.
	Stream = if
		Method =:= <<"HEAD">> ->
			Stream0;
		Size =:= 0, IsFin =:= fin, OutState =:= chunked ->
			ok = maybe_socket_error(State0,
				Transport:send(Socket, <<"0\r\n\r\n">>)),
			Stream0;
		Size =:= 0 ->
			Stream0;
		is_tuple(Data), OutState =:= chunked ->
			ok = maybe_socket_error(State0,
				Transport:send(Socket, [integer_to_binary(Size, 16), <<"\r\n">>])),
			sendfile(State0, Data),
			ok = maybe_socket_error(State0,
				Transport:send(Socket,
					case IsFin of
						fin -> <<"\r\n0\r\n\r\n">>;
						nofin -> <<"\r\n">>
					end)
			),
			Stream0;
		OutState =:= chunked ->
			ok = maybe_socket_error(State0,
				Transport:send(Socket, [
					integer_to_binary(Size, 16), <<"\r\n">>, Data,
					case IsFin of
						fin -> <<"\r\n0\r\n\r\n">>;
						nofin -> <<"\r\n">>
					end
				])
			),
			Stream0;
		OutState =:= streaming ->
			#stream{local_sent_size=SentSize0, local_expected_size=ExpectedSize} = Stream0,
			SentSize = SentSize0 + Size,
			if
				%% ExpectedSize may be undefined, which is > any integer value.
				SentSize > ExpectedSize ->
					terminate(State0, response_body_too_large);
				is_tuple(Data) ->
					sendfile(State0, Data);
				true ->
					ok = maybe_socket_error(State0, Transport:send(Socket, Data))
			end,
			Stream0#stream{local_sent_size=SentSize}
	end,
	State1 = case IsFin of
		fin -> State0#state{out_state=done};
		nofin -> State0
	end,
	State = maybe_reset_idle_timeout(State1),
	commands(State#state{stream=Stream}, Tail);
commands(State0=#state{socket=Socket, transport=Transport},
		[{trailers, Trailers0}|Tail]) ->
	Trailers = case maybe_invalid_response_headers(Trailers0, State0) of
		error_terminate ->
			%% When there are invalid trailer headers the only thing
			%% we can do is drop the connection.
			Reason = {internal_error, invalid_response_header,
				'An invalid response header was detected in trailers.'},
			terminate(State0, Reason);
		{ok, Trailers1} ->
			Trailers1
	end,
	case stream_te(State0) of
		trailers ->
			ok = maybe_socket_error(State0,
				Transport:send(Socket, [
					<<"0\r\n">>,
					cow_http:headers(maps:to_list(Trailers)),
					<<"\r\n">>
				])
			);
		no_trailers ->
			ok = maybe_socket_error(State0,
				Transport:send(Socket, <<"0\r\n\r\n">>));
		not_chunked ->
			ok
	end,
	State = maybe_reset_idle_timeout(State0#state{out_state=done}),
	commands(State, Tail);
%% Protocol takeover.
commands(State0=#state{ref=Ref, parent=Parent, socket=Socket, transport=Transport,
		out_state=OutState, buffer=Buffer, stream=Stream0, children=Children},
		[{switch_protocol, Headers0, Protocol, InitialState}|_Tail]) ->
	Headers = case maybe_invalid_response_headers(Headers0, State0) of
		error_terminate ->
			Reason = {internal_error, invalid_response_header,
				'An invalid response header was detected when switching protocol.'},
			terminate(stream_terminate(State0, Reason), Reason);
		{ok, Headers1} ->
			Headers1
	end,
	State1 = cancel_timeout(State0),
	%% Before we send the 101 response we need to stop receiving data
	%% from the socket, otherwise the data might be receive before the
	%% call to flush/0 and we end up inadvertently dropping a packet.
	%%
	%% The request body is not read here. Bytes left in the buffer
	%% are given to the new protocol.
	State = passive(State1),
	%% Send a 101 response if necessary, then terminate the stream.
	#stream{id=StreamID} = Stream0,
	#state{stream=Stream} = case OutState of
		wait -> info(State, StreamID, {inform, 101, Headers});
		_ -> State
	end,
	#stream{state=StreamState} = Stream,
	stream_call_terminate(StreamID, switch_protocol, StreamState, State),
	%% Terminate children processes and flush any remaining messages from the mailbox.
	cowboy_children:terminate(Children),
	flush(Parent),
	%% Turn off the trap_exit process flag
	%% since this process will no longer be a supervisor.
	process_flag(trap_exit, false),
	Protocol:takeover(Parent, Ref, Socket, Transport,
		opts_for_upgrade(State), Buffer, InitialState);
%% Set options dynamically.
commands(State0, [{set_options, SetOpts}|Tail]) ->
	State = maps:fold(fun
		(chunked, Chunked, StateF=#state{overriden_opts=Opts}) ->
			StateF#state{overriden_opts=Opts#{chunked => Chunked}};
		(idle_timeout, IdleTimeout, StateF=#state{overriden_opts=Opts}) ->
			set_timeout(StateF#state{overriden_opts=Opts#{idle_timeout => IdleTimeout}},
				idle_timeout);
		(_, _, StateF) ->
			StateF
	end, State0, SetOpts),
	commands(State, Tail);
%% Stream shutdown.
commands(State, [stop|_Tail]) ->
	%% @todo Do we want to run the commands after a stop?
	%% @todo We currently wait for the stop command before we
	%% continue with the next request/response. In theory, if
	%% the request body was read fully and the response body
	%% was sent fully we should be able to start working on
	%% the next request concurrently. This can be done as a
	%% future optimization.
	maybe_terminate(State);
%% Log event.
commands(State=#state{opts=Opts}, [Log={log, _, _, _}|Tail]) ->
	cowboy:log(Log, Opts),
	commands(State, Tail);
%% HTTP/1.1 does not support push; ignore.
commands(State, [{push, _, _, _, _, _, _, _}|Tail]) ->
	commands(State, Tail).

validate_response_status(Status) when is_integer(Status) ->
	ok;
validate_response_status(Status) ->
	try cow_http1:ensure_status(Status) of
		_ -> ok
	catch _:_ ->
		error
	end.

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
validate_response_headers({Name, Value, It}, Acc) ->
	try Acc#{cow_http:ensure_token(Name) =>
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

%% The set-cookie header is special; we can only send one cookie per header.
headers_to_list(Headers0=#{<<"set-cookie">> := SetCookies}) ->
	Headers1 = maps:to_list(maps:remove(<<"set-cookie">>, Headers0)),
	Headers1 ++ [{<<"set-cookie">>, Value} || Value <- SetCookies];
headers_to_list(Headers) ->
	maps:to_list(Headers).

sendfile(State=#state{socket=Socket, transport=Transport, opts=Opts},
		{sendfile, Offset, Bytes, Path}) ->
	%% When sendfile is disabled we explicitly use the fallback.
	{ok, _} = maybe_socket_error(State,
		case maps:get(sendfile, Opts, true) of
			true -> Transport:sendfile(Socket, Path, Offset, Bytes);
			false -> ranch_transport:sendfile(Transport, Socket, Path, Offset, Bytes, [])
		end
	),
	ok.

%% Flush messages specific to cowboy_http before handing over the
%% connection to another protocol.
flush(Parent) ->
	receive
		{timeout, _, _} ->
			flush(Parent);
		{{Pid, _}, _} when Pid =:= self() ->
			flush(Parent);
		{'EXIT', Pid, _} when Pid =/= Parent ->
			flush(Parent)
	after 0 ->
		ok
	end.

maybe_terminate(State=#state{last_streamid=StreamID, stream=#stream{id=StreamID}}) ->
	terminate(stream_terminate(State, normal), normal); %% @todo Reason ok?
maybe_terminate(State) ->
	stream_terminate(State, normal).

stream_terminate(State0=#state{opts=Opts, active=Active,
		in_state=InState, out_state=OutState, stream=Stream0,
		children=Children0}, Reason) ->
	#stream{
		id=StreamID,
		version=Version,
		local_expected_size=ExpectedSize,
		local_sent_size=SentSize
	} = Stream0,
	%% Send a response or terminate chunks depending on the current output state.
	State1 = #state{stream=Stream} = case OutState of
		wait when element(1, Reason) =:= internal_error ->
			info(State0, StreamID, {response, 500, #{<<"content-length">> => <<"0">>}, <<>>});
		wait when element(1, Reason) =:= connection_error ->
			info(State0, StreamID, {response, 400, #{<<"content-length">> => <<"0">>}, <<>>});
		wait ->
			info(State0, StreamID, {response, 204, #{}, <<>>});
		chunked when Version =:= 'HTTP/1.1' ->
			info(State0, StreamID, {data, fin, <<>>});
		streaming when SentSize < ExpectedSize ->
			terminate(State0, response_body_too_small);
		_ -> %% done or Version =:= 'HTTP/1.0'
			State0
	end,
	%% Stop the stream, shutdown children and reset overriden options.
	#stream{state=StreamState} = Stream,
	stream_call_terminate(StreamID, Reason, StreamState, State1),
	Children = cowboy_children:shutdown(Children0, StreamID),
	State = State1#state{overriden_opts=#{}, stream=undefined, children=Children},
	%% We want to drop the connection if the body was not read fully
	%% and we don't know its length or more remains to be read than
	%% configuration allows.
	MaxSkipBodyLength = maps:get(max_skip_body_length, Opts, 1000000),
	case InState of
		#ps_body{length=undefined} ->
			terminate(State, skip_body_unknown_length);
		#ps_body{length=Len, received=Received}
				when Received + MaxSkipBodyLength < Len ->
			terminate(State, skip_body_too_large);
		_ ->
			%% Enable active mode again if it was disabled.
			StateN = case Active of
				true -> State;
				false -> active(State)
			end,
			StateN#state{out_state=wait, flow=infinity}
	end.

stream_call_terminate(StreamID, Reason, StreamState, #state{opts=Opts}) ->
	try
		cowboy_stream:terminate(StreamID, Reason, StreamState)
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(terminate,
			[StreamID, Reason, StreamState],
			Class, Exception, Stacktrace), Opts)
	end.

maybe_req_close(#state{opts=#{http10_keepalive := false}}, _, 'HTTP/1.0') ->
	close;
maybe_req_close(_, #{<<"connection">> := Conn}, 'HTTP/1.0') ->
	try cow_http_hd:parse_connection(Conn) of
		Conns ->
			case lists:member(<<"keep-alive">>, Conns) of
				true -> keepalive;
				false -> close
			end
	catch _:_ ->
		bad_connection_header
	end;
maybe_req_close(_, _, 'HTTP/1.0') ->
	close;
maybe_req_close(_, #{<<"connection">> := Conn}, 'HTTP/1.1') ->
	try connection_hd_is_close(Conn) of
		true -> close;
		false -> keepalive
	catch _:_ ->
		bad_connection_header
	end;
maybe_req_close(_, _, _) ->
	keepalive.

connection(State=#state{last_streamid=StreamID, stream=#stream{id=StreamID}},
		Headers=#{<<"connection">> := Conn}) ->
	case connection_hd_is_close(Conn) of
		true -> {State, Headers};
		%% @todo Here we need to remove keep-alive and add close, not just add close.
		false -> {State, Headers#{<<"connection">> => [<<"close, ">>, Conn]}}
	end;
connection(State=#state{last_streamid=StreamID, stream=#stream{id=StreamID}},
		Headers) ->
	{State, Headers#{<<"connection">> => <<"close">>}};
connection(State=#state{stream=#stream{id=StreamID}},
		Headers=#{<<"connection">> := Conn}) ->
	case connection_hd_is_close(Conn) of
		true -> {State#state{last_streamid=StreamID}, Headers};
		%% @todo Here we need to set keep-alive only if it wasn't set before.
		false -> {State, Headers}
	end;
connection(State=#state{stream=#stream{version='HTTP/1.0'}}, Headers) ->
	{State, Headers#{<<"connection">> => <<"keep-alive">>}};
connection(State, Headers) ->
	{State, Headers}.

connection_hd_is_close(Conn) ->
	Conns = cow_http_hd:parse_connection(iolist_to_binary(Conn)),
	lists:member(<<"close">>, Conns).

%% HEAD has no message body or trailer section. (RFC9112 6.3)
stream_te(#state{stream=#stream{method= <<"HEAD">>}}) ->
	not_chunked;
stream_te(#state{out_state=streaming}) ->
	not_chunked;
%% No TE header was sent.
stream_te(#state{stream=#stream{te=undefined}}) ->
	no_trailers;
stream_te(#state{stream=#stream{te=TE0}}) ->
	try cow_http_hd:parse_te(TE0) of
		{TE1, _} -> TE1
	catch _:_ ->
		%% If we can't parse the TE header, assume we can't send trailers.
		no_trailers
	end.

%% This function is only called when an error occurs on a new stream.
-spec error_terminate(cowboy:http_status(), #state{}, _) -> no_return().

error_terminate(StatusCode, State=#state{ref=Ref, peer=Peer, in_state=StreamState}, Reason) ->
	PartialReq = case StreamState of
		#ps_request_line{} -> #{
			ref => Ref,
			peer => Peer
		};
		#ps_header{method=Method, path=Path, qs=Qs,
				version=Version, headers=ReqHeaders} -> #{
			ref => Ref,
			peer => Peer,
			method => Method,
			path => Path,
			qs => Qs,
			version => Version,
			headers => build_headers(ReqHeaders)
		}
	end,
	early_error(StatusCode, State, Reason, PartialReq, #{<<"connection">> => <<"close">>}),
	terminate(State, Reason).

early_error(StatusCode, State, Reason, PartialReq) ->
	early_error(StatusCode, State, Reason, PartialReq, #{}).

early_error(StatusCode, State=#state{opts=Opts, in_streamid=StreamID},
		Reason, PartialReq, RespHeaders0) ->
	RespHeaders1 = RespHeaders0#{<<"content-length">> => <<"0">>},
	Resp0 = {response, StatusCode, RespHeaders1, <<>>},
	try cowboy_stream:early_error(StreamID, Reason, PartialReq, Resp0, Opts) of
		{response, StatusCode1, RespHeaders, RespBody} ->
			case maybe_invalid_response_headers(RespHeaders, State) of
				error_terminate ->
					%% We still need to send an error response, so send what we
					%% initially wanted to send. It's better than nothing.
					early_error_resp(Resp0, State),
					terminate(State, {internal_error, invalid_response_header,
						'An invalid response header was detected.'});
				{ok, RespHeaders2} ->
					%% @todo We shouldn't send the body when the method is HEAD.
					%% @todo Technically we allow the sendfile tuple.
					early_error_resp({response, StatusCode1, RespHeaders2, RespBody}, State)
			end
	catch Class:Exception:Stacktrace ->
		cowboy:log(cowboy_stream:make_error_log(early_error,
			[StreamID, Reason, PartialReq, Resp0, Opts],
			Class, Exception, Stacktrace), Opts),
		%% We still need to send an error response, so send what we
		%% initially wanted to send. It's better than nothing.
		early_error_resp(Resp0, State)
	end.

early_error_resp({response, StatusCode0, RespHeaders, RespBody},
		State=#state{socket=Socket, transport=Transport}) ->
	StatusCode = case validate_response_status(StatusCode0) of
		ok -> StatusCode0;
		error -> 500
	end,
	ok = maybe_socket_error(State,
		Transport:send(Socket, [
			cow_http:response(StatusCode, 'HTTP/1.1', maps:to_list(RespHeaders)),
			RespBody
		])
	).

initiate_closing(State=#state{stream=undefined}, Reason) ->
	terminate(State, Reason);
initiate_closing(State=#state{stream=#stream{id=LastStreamID}}, _Reason) ->
	State#state{last_streamid=LastStreamID}.

%% Function replicated in cowboy_http2.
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
terminate(State=#state{children=Children}, Reason) ->
	terminate_last_stream(State, Reason),
	cowboy_children:terminate(Children),
	terminate_linger(State),
	exit({shutdown, Reason}).

terminate_last_stream(#state{stream=undefined}, _) ->
	ok;
terminate_last_stream(State=#state{stream=#stream{id=StreamID, state=StreamState}}, Reason) ->
	stream_call_terminate(StreamID, Reason, StreamState, State),
	ok.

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

%% System callbacks.

-spec system_continue(_, _, #state{} | linger_misc()) -> ok.

system_continue(_, _, {linger, State, TimerRef, Messages}) ->
	terminate_linger_loop(State, TimerRef, Messages);
system_continue(_, _, State) ->
	before_loop(State).

-spec system_terminate(any(), _, _, #state{} | linger_misc()) -> no_return().

%% We are already closing the connection. We stop immediately instead
%% of waiting for the rest of the linger timeout and for queued data
%% to be sent, so that we exit with the reason given to sys:terminate/2,3.
%% The socket is reset because {linger, {true, 0}} is set.
system_terminate(Reason0, _, _, {linger, _, _, _}) ->
	Reason = {stop, {exit, Reason0}, 'sys:terminate/2,3 was called.'},
	exit({shutdown, Reason});
system_terminate(Reason0, _, _, State) ->
	Reason = {stop, {exit, Reason0}, 'sys:terminate/2,3 was called.'},
	before_loop(initiate_closing(State, Reason)).

-spec system_code_change(Misc, _, _, _) -> {ok, Misc}
	when Misc::#state{} | linger_misc().

system_code_change(Misc, _, _, _) ->
	{ok, Misc}.
