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

-module(ws_handler_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [config/2]).
-import(ct_helper, [doc/1]).
-import(cowboy_test, [gun_open/1]).
-import(cowboy_test, [gun_open/2]).
-import(cowboy_test, [gun_down/1]).

%% ct.

all() ->
	[
		{group, h1},
		{group, h1_hibernate},
		{group, h2},
		{group, h2_relay}
	].

%% @todo Test against HTTP/2 too.
groups() ->
	AllTests = ct_helper:all(?MODULE),
	[
		{h1, [parallel], AllTests},
		{h1_hibernate, [parallel], AllTests},
		%% The websocket_deflate_false test isn't compatible with HTTP/2.
		{h2, [parallel], AllTests -- [websocket_deflate_false]},
		{h2_relay, [parallel], AllTests -- [websocket_deflate_false]}
	].

init_per_group(Name, Config)
		when Name =:= h1; Name =:= h1_hibernate ->
	cowboy_test:init_http(Name, #{
		env => #{dispatch => init_dispatch(Name)}
	}, Config);
init_per_group(Name, Config)
		when Name =:= h2; Name =:= h2_relay ->
	cowboy_test:init_http2(Name, #{
		enable_connect_protocol => true,
		env => #{dispatch => init_dispatch(Name)}
	}, Config).

end_per_group(Name, _) ->
	cowboy:stop_listener(Name).

init_per_testcase(Name, Config) when
		Name =:= websocket_data_delivery_n;
		Name =:= websocket_data_delivery_n_passive;
		Name =:= websocket_data_delivery_n_conn_window;
		Name =:= websocket_relay_send_pause;
		Name =:= websocket_relay_conn_pause;
		Name =:= websocket_relay_pause_reset;
		Name =:= websocket_relay_closed_reset;
		Name =:= websocket_relay_send_timeout;
		Name =:= websocket_relay_fin_ack;
		Name =:= websocket_relay_fin_flush_ack;
		Name =:= websocket_relay_pong_timeout ->
	case config(ref, Config) of
		h2_relay -> Config;
		_ -> {skip, "HTTP/2 relay only."}
	end;
init_per_testcase(_, Config) ->
	Config.

%% Dispatch configuration.

init_dispatch(Name) ->
	InitialState = case Name of
		h1_hibernate -> #{run_or_hibernate => hibernate};
		h2_relay -> #{run_or_hibernate => run, data_delivery => relay};
		_ -> #{run_or_hibernate => run}
	end,
	cowboy_router:compile([{'_', [
		{"/init", ws_init_commands_h, InitialState},
		{"/handle", ws_handle_commands_h, InitialState},
		{"/info", ws_info_commands_h, InitialState},
		{"/trap_exit", ws_init_h, InitialState},
		{"/active", ws_active_commands_h, InitialState},
		{"/delivery_n/:n", ws_delivery_n_h, InitialState},
		{"/delivery_n/:n/:mode", ws_delivery_n_h, InitialState},
		{"/deflate", ws_deflate_commands_h, InitialState},
		{"/set_options", ws_set_options_commands_h, InitialState},
		{"/shutdown_reason", ws_shutdown_reason_commands_h, InitialState},
		{"/terminate", ws_terminate_h, InitialState}
	]}]).

%% Support functions for testing using Gun.

gun_open_ws(Config, Path, Commands) ->
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, Path, [
		{<<"x-commands">>, base64:encode(term_to_binary(Commands))}
	]),
	receive
		{gun_upgrade, ConnPid, StreamRef, [<<"websocket">>], _} ->
			{ok, ConnPid, StreamRef};
		{gun_response, ConnPid, _, _, Status, Headers} ->
			exit({ws_upgrade_failed, Status, Headers});
		{gun_error, ConnPid, StreamRef, Reason} ->
			exit({ws_upgrade_failed, Reason})
	after 1000 ->
		error(timeout)
	end.

do_await_enable_connect_protocol(http, _) ->
	ok;
do_await_enable_connect_protocol(http2, ConnPid) ->
	{notify, settings_changed, #{enable_connect_protocol := true}}
		= gun:await(ConnPid, undefined), %% @todo Maybe have a gun:await/1?
	ok.

receive_ws(ConnPid, StreamRef) ->
	receive
		{gun_ws, ConnPid, StreamRef, Frame} ->
			{ok, Frame}
	after 1000 ->
		{error, timeout}
	end.

ensure_handle_is_called(ConnPid, StreamRef, "/handle") ->
	gun:ws_send(ConnPid, StreamRef, {text, <<"Necessary to trigger websocket_handle/2.">>});
ensure_handle_is_called(_, _, _) ->
	ok.

do_receive(Tag) ->
	receive
		Msg when element(1, Msg) =:= Tag ->
			Msg
	after 1000 ->
		ct:pal("do_receive(~p): ~p", [Tag, process_info(self(), messages)]),
		error(timeout)
	end.

%% Tests.

websocket_init_nothing(Config) ->
	doc("Nothing happens when websocket_init/1 returns no commands."),
	do_nothing(Config, "/init").

websocket_handle_nothing(Config) ->
	doc("Nothing happens when websocket_handle/2 returns no commands."),
	do_nothing(Config, "/handle").

websocket_info_nothing(Config) ->
	doc("Nothing happens when websocket_info/2 returns no commands."),
	do_nothing(Config, "/info").

do_nothing(Config, Path) ->
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, Path, []),
	ensure_handle_is_called(ConnPid, StreamRef, Path),
	{error, timeout} = receive_ws(ConnPid, StreamRef),
	gun:close(ConnPid).

websocket_init_invalid(Config) ->
	doc("The connection must be closed when websocket_init/1 returns an invalid command."),
	do_invalid(Config, "/init").

websocket_handle_invalid(Config) ->
	doc("The connection must be closed when websocket_handle/2 returns an invalid command."),
	do_invalid(Config, "/init").

websocket_info_invalid(Config) ->
	doc("The connection must be closed when websocket_info/2 returns an invalid command."),
	do_invalid(Config, "/info").

do_invalid(Config, Path) ->
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, Path, bad),
	ensure_handle_is_called(ConnPid, StreamRef, Path),
	case config(protocol, Config) of
		%% HTTP/1.1 closes the connection.
		http -> gun_down(ConnPid);
		%% HTTP/2 terminates the stream.
		http2 ->
			receive {gun_error, ConnPid, StreamRef, {stream_error, internal_error, _}} -> ok
			after 500 -> error(timeout) end
	end.

websocket_init_one_frame(Config) ->
	doc("A single frame is received when websocket_init/1 returns it as a command."),
	do_one_frame(Config, "/init").

websocket_handle_one_frame(Config) ->
	doc("A single frame is received when websocket_handle/2 returns it as a command."),
	do_one_frame(Config, "/handle").

websocket_info_one_frame(Config) ->
	doc("A single frame is received when websocket_info/2 returns it as a command."),
	do_one_frame(Config, "/info").

do_one_frame(Config, Path) ->
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, Path, [
		{text, <<"One frame!">>}
	]),
	ensure_handle_is_called(ConnPid, StreamRef, Path),
	{ok, {text, <<"One frame!">>}} = receive_ws(ConnPid, StreamRef),
	gun:close(ConnPid).

websocket_init_many_frames(Config) ->
	doc("Multiple frames are received when websocket_init/1 returns them as commands."),
	do_many_frames(Config, "/init").

websocket_handle_many_frames(Config) ->
	doc("Multiple frames are received when websocket_handle/2 returns them as commands."),
	do_many_frames(Config, "/handle").

websocket_info_many_frames(Config) ->
	doc("Multiple frames are received when websocket_info/2 returns them as commands."),
	do_many_frames(Config, "/info").

do_many_frames(Config, Path) ->
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, Path, [
		{text, <<"One frame!">>},
		{binary, <<"Two frames!">>}
	]),
	ensure_handle_is_called(ConnPid, StreamRef, Path),
	{ok, {text, <<"One frame!">>}} = receive_ws(ConnPid, StreamRef),
	{ok, {binary, <<"Two frames!">>}} = receive_ws(ConnPid, StreamRef),
	gun:close(ConnPid).

websocket_init_close_frame(Config) ->
	doc("A single close frame is received when websocket_init/1 returns it as a command."),
	do_close_frame(Config, "/init").

websocket_handle_close_frame(Config) ->
	doc("A single close frame is received when websocket_handle/2 returns it as a command."),
	do_close_frame(Config, "/handle").

websocket_info_close_frame(Config) ->
	doc("A single close frame is received when websocket_info/2 returns it as a command."),
	do_close_frame(Config, "/info").

do_close_frame(Config, Path) ->
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, Path, [close]),
	ensure_handle_is_called(ConnPid, StreamRef, Path),
	{ok, close} = receive_ws(ConnPid, StreamRef),
	case config(protocol, Config) of
		http -> gun_down(ConnPid);
		http2 -> ok
	end.

websocket_init_many_frames_then_close_frame(Config) ->
	doc("Multiple frames are received followed by a close frame "
		"when websocket_init/1 returns them as commands."),
	do_many_frames_then_close_frame(Config, "/init").

websocket_handle_many_frames_then_close_frame(Config) ->
	doc("Multiple frames are received followed by a close frame "
		"when websocket_handle/2 returns them as commands."),
	do_many_frames_then_close_frame(Config, "/handle").

websocket_info_many_frames_then_close_frame(Config) ->
	doc("Multiple frames are received followed by a close frame "
		"when websocket_info/2 returns them as commands."),
	do_many_frames_then_close_frame(Config, "/info").

do_many_frames_then_close_frame(Config, Path) ->
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, Path, [
		{text, <<"One frame!">>},
		{binary, <<"Two frames!">>},
		close
	]),
	ensure_handle_is_called(ConnPid, StreamRef, Path),
	{ok, {text, <<"One frame!">>}} = receive_ws(ConnPid, StreamRef),
	{ok, {binary, <<"Two frames!">>}} = receive_ws(ConnPid, StreamRef),
	{ok, close} = receive_ws(ConnPid, StreamRef),
	case config(protocol, Config) of
		http -> gun_down(ConnPid);
		http2 -> ok
	end.

websocket_init_trap_exit_false(Config) ->
	doc("The trap_exit process flag must be set back to false before "
		"the connection is taken over by Websocket."),
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, "/trap_exit?reply_trap_exit", []),
	{ok, {text, <<"trap_exit: false">>}} = receive_ws(ConnPid, StreamRef),
	ok.

websocket_active_false(Config) ->
	doc("The {active, false} command stops receiving data from the socket. "
		"The {active, true} command reenables it."),
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, "/active", []),
	%% We must exhaust the HTTP/2 flow control window
	%% otherwise the frame will be received even if active mode is disabled.
	gun:ws_send(ConnPid, StreamRef, {binary, <<0:100000/unit:8>>}),
	gun:ws_send(ConnPid, StreamRef, {text, <<"Not received until the handler enables active again.">>}),
	{error, timeout} = receive_ws(ConnPid, StreamRef),
	{ok, {binary, _}} = receive_ws(ConnPid, StreamRef),
	{ok, {text, <<"Not received until the handler enables active again.">>}}
		= receive_ws(ConnPid, StreamRef),
	gun:close(ConnPid).

websocket_data_delivery_n(Config) ->
	doc("HTTP/2 relay keeps delivering after data_delivery_n acknowledgements."),
	%% N=1 acknowledges every DATA frame. Ten 10000-byte
	%% messages exceed the initial 65535 window, so they
	%% only all come back when that acknowledgement
	%% replenishes the stream window.
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, "/delivery_n/1", []),
	Frame = binary:copy(<<"x">>, 10000),
	_ = [gun:ws_send(ConnPid, StreamRef, {text, Frame})
		|| _ <- lists:seq(1, 10)],
	_ = [{ok, {text, Frame}} = receive_ws(ConnPid, StreamRef)
		|| _ <- lists:seq(1, 10)],
	gun:close(ConnPid).

websocket_data_delivery_n_passive(Config) ->
	doc("Frames already in the window are delivered while active is false. "
		"Active resumes the rest."),
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, "/delivery_n/1/passive", []),
	{ok, {text, PidBin}} = receive_ws(ConnPid, StreamRef),
	WsPid = list_to_pid(binary_to_list(PidBin)),
	gun:ws_send(ConnPid, StreamRef, {text, <<"one">>}),
	{ok, {text, <<"one">>}} = receive_ws(ConnPid, StreamRef),
	%% Ten 10000-byte messages do not fit in the initial window.
	%% The ones that do are delivered while passive. Active
	%% applies the stored acknowledgement and the rest arrive.
	Frame = binary:copy(<<"x">>, 10000),
	_ = [gun:ws_send(ConnPid, StreamRef, {text, Frame})
		|| _ <- lists:seq(1, 10)],
	Got = do_receive_ws_while(ConnPid, StreamRef, Frame, 0),
	true = (Got > 0) andalso (Got < 10),
	WsPid ! go_active,
	_ = [{ok, {text, Frame}} = receive_ws(ConnPid, StreamRef)
		|| _ <- lists:seq(1, 10 - Got)],
	gun:close(ConnPid).

do_receive_ws_while(ConnPid, StreamRef, Frame, N) ->
	case receive_ws(ConnPid, StreamRef) of
		{ok, {text, Frame}} ->
			do_receive_ws_while(ConnPid, StreamRef, Frame, N + 1);
		{error, timeout} ->
			N
	end.

websocket_data_delivery_n_conn_window(Config) ->
	doc("Pausing one relay stream does not stop another stream."),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	Paused = gun:ws_upgrade(ConnPid, "/delivery_n/1/hold", []),
	receive
		{gun_upgrade, ConnPid, Paused, [<<"websocket">>], _} ->
			ok
	end,
	gun:ws_send(ConnPid, Paused, {binary, term_to_binary({self(), go})}),
	HoldPid = receive
		{holding, Pid} ->
			Pid
	end,
	%% The paused stream stops at its initial window. Thirty
	%% 10000-byte messages exceed the connection window
	%% that pause restores, so the other stream must
	%% replenish its own window and the connection window.
	Other = gun:ws_upgrade(ConnPid, "/delivery_n/100", []),
	receive
		{gun_upgrade, ConnPid, Other, [<<"websocket">>], _} ->
			ok
	end,
	Frame = binary:copy(<<"x">>, 10000),
	_ = [gun:ws_send(ConnPid, Paused, {text, Frame})
		|| _ <- lists:seq(1, 30)],
	_ = [gun:ws_send(ConnPid, Other, {text, Frame})
		|| _ <- lists:seq(1, 30)],
	_ = [{ok, {text, Frame}} = receive_ws(ConnPid, Other)
		|| _ <- lists:seq(1, 30)],
	HoldPid ! release,
	gun:close(ConnPid).

websocket_relay_send_pause(Config0) ->
	doc("HTTP/2 relay acks a send that stays under the stream buffer limit. "
		"The send that crosses waits until a window update."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		%% A 100-byte binary frame is 102 bytes on the wire.
		%% The second crosses a 200-byte buffer and waits for the ack.
		max_stream_buffer_size => 200,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{_, _} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		WsPid = do_pause_ready(Socket, 1),
		Payload = binary:copy(<<$x>>, 100),
		%% Under the limit. The next frame crosses it and waits.
		%% Wait until the session has handed the frame to the connection,
		%% then until the connection has accepted it.
		WsPid ! {send, Payload},
		receive sent -> ok end,
		do_pause_ping(Socket),
		WsPid ! {send, Payload},
		receive
			sent -> error(continued)
		after 1000 ->
			ok
		end,
		ok = gen_tcp:send(Socket, cow_http2:window_update(1, 65535)),
		receive sent -> ok end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

websocket_relay_conn_pause(Config0) ->
	doc("HTTP/2 relay withholds the ack when the connection send buffer is full. "
		"Draining one stream acks the other."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		%% A 100-byte binary frame is 102 bytes on the wire.
		%% The second crosses a 200-byte buffer and waits for the ack.
		max_connection_buffer_size => 200,
		max_stream_buffer_size => 100000,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{Enc1, Dec1} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		A = do_pause_ready(Socket, 1),
		Payload = binary:copy(<<$x>>, 100),
		%% Wait until the session has handed the frame to the connection,
		%% then until the connection has accepted it.
		A ! {send, Payload},
		receive sent -> ok end,
		do_pause_ping(Socket),
		%% The frame that crosses the connection buffer waits.
		A ! {send, Payload},
		receive
			sent -> error(continued)
		after 1000 ->
			ok
		end,
		{_, _} = do_pause_connect(Socket, 3, "/send_pause", Enc1, Dec1),
		B = do_pause_ready(Socket, 3),
		%% The connection buffer is already full. This send waits too.
		B ! {send, Payload},
		receive
			sent -> error(continued)
		after 1000 ->
			ok
		end,
		ok = gen_tcp:send(Socket, cow_http2:window_update(1, 65535)),
		receive sent -> ok end,
		receive sent -> ok end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

websocket_relay_pause_reset(Config0) ->
	doc("Resetting the stream that holds queued DATA acks the other relay."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		%% A 100-byte binary frame is 102 bytes on the wire.
		%% The second crosses a 200-byte buffer and waits for the ack.
		max_connection_buffer_size => 200,
		max_stream_buffer_size => 100000,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{Enc1, Dec1} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		A = do_pause_ready(Socket, 1),
		Payload = binary:copy(<<$x>>, 100),
		%% A fills the connection buffer and waits.
		%% Wait until the session has handed the frame to the connection,
		%% then until the connection has accepted it.
		A ! {send, Payload},
		receive sent -> ok end,
		do_pause_ping(Socket),
		A ! {send, Payload},
		receive
			sent -> error(continued)
		after 1000 ->
			ok
		end,
		%% B waits on the same buffer. No frame is acked.
		{_, _} = do_pause_connect(Socket, 3, "/send_pause", Enc1, Dec1),
		B = do_pause_ready(Socket, 3),
		B ! {send, Payload},
		receive
			sent -> error(continued)
		after 1000 ->
			ok
		end,
		%% Discard A's queue. B must proceed with no window update.
		ok = gen_tcp:send(Socket, cow_http2:rst_stream(1, cancel)),
		receive sent -> ok end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

websocket_relay_closed_reset(Config0) ->
	doc("Resetting the stream that holds queued DATA acks a relay "
		"whose own stream has already finished."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		%% A 100-byte binary frame is 102 bytes on the wire.
		%% The second crosses a 200-byte buffer and waits for the ack.
		max_connection_buffer_size => 200,
		max_stream_buffer_size => 100000,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{Enc1, Dec1} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		B = do_pause_ready(Socket, 1),
		Payload = binary:copy(<<$x>>, 100),
		%% B fills the connection buffer and waits. Its window stays shut.
		%% Wait until the session has handed the frame to the connection,
		%% then until the connection has accepted it.
		B ! {send, Payload},
		receive sent -> ok end,
		do_pause_ping(Socket),
		B ! {send, Payload},
		receive
			sent -> error(continued)
		after 1000 ->
			ok
		end,
		%% A starts while that buffer is full, so it is already blocked.
		{_, _} = do_pause_connect(Socket, 3, "/send_pause", Enc1, Dec1),
		A = do_pause_ready(Socket, 3),
		%% Half-close A and open its window. The close is written at once.
		ok = gen_tcp:send(Socket, [
			cow_http2:data(3, fin, <<>>),
			cow_http2:window_update(3, 65535)
		]),
		do_pause_ping(Socket),
		Monitor = monitor(process, A),
		A ! close,
		receive
			{'DOWN', Monitor, process, A, normal} -> error(closed_early)
		after 500 ->
			ok
		end,
		%% Discard B. A has nothing queued and must be acked.
		ok = gen_tcp:send(Socket, cow_http2:rst_stream(1, cancel)),
		receive
			{'DOWN', Monitor, process, A, normal} -> ok
		end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

websocket_relay_send_timeout(Config0) ->
	doc("A relay send that never gets an ack terminates and resets the stream."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		max_stream_buffer_size => 0,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{_, _} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		WsPid = do_pause_ready(Socket, 1),
		WsPid ! {send, <<$x>>},
		receive
			{terminated, {error, timeout}} -> ok
		end,
		%% Skip flow-control updates. The reset is INTERNAL_ERROR,
		%% and the queued frame must not be written afterwards.
		Rst = fun Rst() ->
			{ok, << Len:24, Type:8, Flags:8, _:1, StreamID:31 >>}
				= gen_tcp:recv(Socket, 9, 2000),
			Payload = case Len of
				0 -> <<>>;
				_ ->
					{ok, Data} = gen_tcp:recv(Socket, Len, 2000),
					Data
			end,
			case {Type, Flags, StreamID, Payload} of
				{3, _, 1, <<2:32>>} -> ok;
				{8, _, _, _} -> Rst();
				Frame -> error({expected_internal_error, Frame})
			end
		end,
		ok = Rst(),
		ok = gen_tcp:send(Socket, [
			cow_http2:window_update(1, 65535),
			cow_http2:ping(0)
		]),
		{ok, << Len:24, Type:8, Flags:8, _:1, StreamID:31 >>}
			= gen_tcp:recv(Socket, 9, 2000),
		Payload = case Len of
			0 -> <<>>;
			_ ->
				{ok, Data} = gen_tcp:recv(Socket, Len, 2000),
				Data
		end,
		case {Type, Flags, StreamID, Payload} of
			{6, 1, 0, _} -> ok;
			{8, _, _, _} ->
				{ok, << Len2:24, 6:8, 1:8, _:1, 0:31 >>}
					= gen_tcp:recv(Socket, 9, 2000),
				case Len2 of
					0 -> ok;
					_ ->
						{ok, _} = gen_tcp:recv(Socket, Len2, 2000),
						ok
				end;
			Frame ->
				error({data_after_reset, Frame})
		end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

websocket_relay_fin_ack(Config0) ->
	doc("A relay close is acked when the client has already half-closed the stream."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{_, _} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		WsPid = do_pause_ready(Socket, 1),
		%% Remote fin, then enough stream window to send the close.
		ok = gen_tcp:send(Socket, [
			cow_http2:data(1, fin, <<>>),
			cow_http2:window_update(1, 65535)
		]),
		do_pause_ping(Socket),
		Monitor = monitor(process, WsPid),
		WsPid ! close,
		receive
			{'DOWN', Monitor, process, WsPid, normal} -> ok
		end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

websocket_relay_fin_flush_ack(Config0) ->
	doc("A queued relay close is acked when the flush completes the stream."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		max_stream_buffer_size => 0,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{_, _} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		WsPid = do_pause_ready(Socket, 1),
		ok = gen_tcp:send(Socket, cow_http2:data(1, fin, <<>>)),
		do_pause_ping(Socket),
		Monitor = monitor(process, WsPid),
		WsPid ! close,
		receive
			{'DOWN', Monitor, process, WsPid, normal} -> error(closed_early)
		after 500 ->
			ok
		end,
		ok = gen_tcp:send(Socket, cow_http2:window_update(1, 65535)),
		receive
			{'DOWN', Monitor, process, WsPid, normal} -> ok
		end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

websocket_relay_pong_timeout(Config0) ->
	doc("An automatic pong that never gets an ack terminates the session."),
	Config = cowboy_test:init_http(?FUNCTION_NAME, #{
		enable_connect_protocol => true,
		max_stream_buffer_size => 0,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/send_pause", ws_send_pause_h, #{data_delivery => relay}}
		]}])}
	}, Config0),
	try
		{ok, Socket, _} = http2_SUITE:do_handshake(#{initial_window_size => 0}, Config),
		{_, _} = do_pause_connect(Socket, 1, "/send_pause",
			cow_hpack:init(), cow_hpack:init()),
		_ = do_pause_ready(Socket, 1),
		Ping = <<1:1, 0:3, 9:4, 1:1, 0:7, 16#37fa213d:32>>,
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Ping)),
		receive
			{terminated, {error, timeout}} -> ok
		end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

do_pause_connect(Socket, StreamID, Path, Enc0, Dec0) ->
	{ReqBlock, Enc} = cow_hpack:encode([
		{<<":method">>, <<"CONNECT">>},
		{<<":protocol">>, <<"websocket">>},
		{<<":scheme">>, <<"http">>},
		{<<":path">>, Path},
		{<<":authority">>, <<"localhost">>},
		{<<"sec-websocket-version">>, <<"13">>},
		{<<"origin">>, <<"http://localhost">>}
	], Enc0),
	ok = gen_tcp:send(Socket, cow_http2:headers(StreamID, nofin, ReqBlock)),
	{ok, << Len:24, 1:8, _:8, StreamID:32 >>} = gen_tcp:recv(Socket, 9, 1000),
	{ok, RespBlock} = gen_tcp:recv(Socket, Len, 1000),
	{RespHeaders, Dec} = cow_hpack:decode(RespBlock, Dec0),
	{_, <<"200">>} = lists:keyfind(<<":status">>, 1, RespHeaders),
	{Enc, Dec}.

do_pause_ready(Socket, StreamID) ->
	Bin = term_to_binary(self()),
	Len = byte_size(Bin),
	true = Len =< 125,
	Mask = 16#37fa213d,
	Masked = ws_SUITE:do_mask(Bin, Mask, <<>>),
	ok = gen_tcp:send(Socket, cow_http2:data(StreamID, nofin,
		<<1:1, 0:3, 2:4, 1:1, Len:7, Mask:32, Masked/binary>>)),
	receive
		{ready, Pid} -> Pid
	end.

do_pause_ping(Socket) ->
	ok = gen_tcp:send(Socket, cow_http2:ping(0)),
	do_pause_ping_ack(Socket).

do_pause_ping_ack(Socket) ->
	{ok, << Len:24, Type:8, Flags:8, _:1, StreamID:31 >>}
		= gen_tcp:recv(Socket, 9, 2000),
	_ = case Len of
		0 -> <<>>;
		_ ->
			{ok, Data} = gen_tcp:recv(Socket, Len, 2000),
			Data
	end,
	case {Type, Flags, StreamID} of
		{6, 1, 0} ->
			ok;
		_ ->
			do_pause_ping_ack(Socket)
	end.

websocket_deflate_false(Config) ->
	doc("The {deflate, false} command temporarily disables compression. "
		"The {deflate, true} command reenables it."),
	%% We disable context takeover so that the compressed data
	%% does not change across all frames.
	{ok, Socket, Headers} = ws_SUITE:do_handshake("/deflate",
		"Sec-WebSocket-Extensions: permessage-deflate; server_no_context_takeover\r\n", Config),
	{_, "permessage-deflate; server_no_context_takeover"}
		= lists:keyfind("sec-websocket-extensions", 1, Headers),
	%% The handler receives a compressed "Hello" frame and
	%% sends back a compressed or uncompressed echo intermittently.
	Mask = 16#11223344,
	CompressedHello = <<242, 72, 205, 201, 201, 7, 0>>,
	MaskedHello = ws_SUITE:do_mask(CompressedHello, Mask, <<>>),
	%% First echo is compressed.
	ok = gen_tcp:send(Socket, <<1:1, 1:1, 0:2, 1:4, 1:1, 7:7, Mask:32, MaskedHello/binary>>),
	{ok, <<1:1, 1:1, 0:2, 1:4, 0:1, 7:7, CompressedHello/binary>>} = gen_tcp:recv(Socket, 0, 6000),
	%% Second echo is not compressed when it is received back.
	ok = gen_tcp:send(Socket, <<1:1, 1:1, 0:2, 1:4, 1:1, 7:7, Mask:32, MaskedHello/binary>>),
	{ok, <<1:1, 0:3, 1:4, 0:1, 5:7, "Hello">>} = gen_tcp:recv(Socket, 0, 6000),
	%% Third echo is compressed again.
	ok = gen_tcp:send(Socket, <<1:1, 1:1, 0:2, 1:4, 1:1, 7:7, Mask:32, MaskedHello/binary>>),
	{ok, <<1:1, 1:1, 0:2, 1:4, 0:1, 7:7, CompressedHello/binary>>} = gen_tcp:recv(Socket, 0, 6000),
	%% Client-initiated close.
	ok = gen_tcp:send(Socket, << 1:1, 0:3, 8:4, 1:1, 0:7, 0:32 >>),
	{ok, << 1:1, 0:3, 8:4, 0:8 >>} = gen_tcp:recv(Socket, 0, 6000),
	{error, closed} = gen_tcp:recv(Socket, 0, 6000),
	ok.

websocket_deflate_ignore_if_not_negotiated(Config) ->
	doc("The {deflate, boolean()} commands are ignored "
		"when compression was not negotiated."),
	{ok, ConnPid, StreamRef} = gun_open_ws(Config, "/deflate", []),
	_ = [begin
		gun:ws_send(ConnPid, StreamRef, {text, <<"Hello.">>}),
		{ok, {text, <<"Hello.">>}} = receive_ws(ConnPid, StreamRef)
	end || _ <- lists:seq(1, 10)],
	gun:close(ConnPid).

websocket_set_options_idle_timeout(Config) ->
	doc("The idle_timeout option can be modified using the "
		"command {set_options, Opts} at runtime."),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, "/set_options"),
	receive
		{gun_upgrade, ConnPid, StreamRef, [<<"websocket">>], _} ->
			ok;
		{gun_response, ConnPid, _, _, Status, Headers} ->
			exit({ws_upgrade_failed, Status, Headers});
		{gun_error, ConnPid, StreamRef, Reason} ->
			exit({ws_upgrade_failed, Reason})
	after 1000 ->
		error(timeout)
	end,
	%% We don't send anything for a short while and confirm
	%% that idle_timeout does not trigger.
	{error, timeout} = gun:await(ConnPid, StreamRef, 2000),
	%% Trigger the change in idle_timeout and confirm that
	%% the connection gets closed soon after.
	gun:ws_send(ConnPid, StreamRef, {text, <<"idle_timeout_short">>}),
	case config(protocol, Config) of
		http ->
			receive
				{gun_down, ConnPid, _, _, _} ->
					ok
			after 2000 ->
				error(timeout)
			end;
		http2 ->
			ok
	end.

websocket_set_options_max_frame_size(Config) ->
	doc("The max_frame_size option can be modified using the "
		"command {set_options, Opts} at runtime."),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, "/set_options"),
	receive
		{gun_upgrade, ConnPid, StreamRef, [<<"websocket">>], _} ->
			ok;
		{gun_response, ConnPid, _, _, Status, Headers} ->
			exit({ws_upgrade_failed, Status, Headers});
		{gun_error, ConnPid, StreamRef, Reason} ->
			exit({ws_upgrade_failed, Reason})
	after 1000 ->
		error(timeout)
	end,
	%% We first send a 1MB frame to confirm that yes, we can
	%% send a frame that large. The default max_frame_size is infinity.
	gun:ws_send(ConnPid, StreamRef, {binary, <<0:8000000>>}),
	{ws, {binary, <<0:8000000>>}} = gun:await(ConnPid, StreamRef),
	%% Trigger the change in max_frame_size. From now on we will
	%% only allow frames of up to 1000 bytes.
	gun:ws_send(ConnPid, StreamRef, {text, <<"max_frame_size_small">>}),
	%% Confirm that we can send frames of up to 1000 bytes.
	gun:ws_send(ConnPid, StreamRef, {binary, <<0:8000>>}),
	{ws, {binary, <<0:8000>>}} = gun:await(ConnPid, StreamRef),
	%% Confirm that sending frames larger than 1000 bytes
	%% results in the closing of the connection.
	gun:ws_send(ConnPid, StreamRef, {binary, <<0:8008>>}),
	case config(protocol, Config) of
		http ->
			receive
				{gun_down, ConnPid, _, _, _} ->
					ok
			after 2000 ->
				error(timeout)
			end;
		http2 ->
			ok
	end.

websocket_shutdown_reason(Config) ->
	doc("The command {shutdown_reason, any()} can be used to "
		"change the shutdown reason of a Websocket connection."),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, "/shutdown_reason", [
		{<<"x-test-pid">>, pid_to_list(self())}
	]),
	{upgrade, [<<"websocket">>], _} = gun:await(ConnPid, StreamRef),
	WsPid = receive {ws_pid, P} -> P after 1000 -> error(timeout) end,
	MRef = monitor(process, WsPid),
	WsPid ! {self(), {?MODULE, ?FUNCTION_NAME}},
	receive
		{'DOWN', MRef, process, WsPid, {shutdown, {?MODULE, ?FUNCTION_NAME}}} ->
			ok
	after 1000 ->
		error(timeout)
	end.

websocket_terminate_close_normal(Config) ->
	doc("Receiving a close frame results in a terminate/3 call. "
		"The Req object is kept in a more compact form by default."),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, "/terminate", [
		{<<"x-test-pid">>, pid_to_list(self())}
	]),
	{upgrade, [<<"websocket">>], _} = gun:await(ConnPid, StreamRef),
	{ws_pid, WsPid} = do_receive(ws_pid),
	MRef = monitor(process, WsPid),
	gun:ws_send(ConnPid, StreamRef, close),
	{terminate, remote, Req} = do_receive(terminate),
	{'DOWN', MRef, process, WsPid, normal} = do_receive('DOWN'),
	%% Confirm terminate/3 was called with a compacted Req.
	true = maps:is_key(path, Req),
	false = maps:is_key(headers, Req),
	ok.

websocket_terminate_close_reason(Config) ->
	doc("Receiving a close frame results in a terminate/3 call. "
		"The Req object is kept in a more compact form by default."),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, "/terminate", [
		{<<"x-test-pid">>, pid_to_list(self())}
	]),
	{upgrade, [<<"websocket">>], _} = gun:await(ConnPid, StreamRef),
	{ws_pid, WsPid} = do_receive(ws_pid),
	MRef = monitor(process, WsPid),
	gun:ws_send(ConnPid, StreamRef, {close, 4000, <<"test-close">>}),
	{terminate, {remote, 4000, <<"test-close">>}, Req} = do_receive(terminate),
	{'DOWN', MRef, process, WsPid, normal} = do_receive('DOWN'),
	%% Confirm terminate/3 was called with a compacted Req.
	true = maps:is_key(path, Req),
	false = maps:is_key(headers, Req),
	ok.

websocket_terminate_socket_close(Config) ->
	doc("The socket getting closed results in a terminate/3 call. "
		"The Req object is kept in a more compact form by default."),
	Protocol = config(protocol, Config),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(Protocol, ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, "/terminate", [
		{<<"x-test-pid">>, pid_to_list(self())}
	]),
	{upgrade, [<<"websocket">>], _} = gun:await(ConnPid, StreamRef),
	{ws_pid, WsPid} = do_receive(ws_pid),
	MRef = monitor(process, WsPid),
	gun:close(ConnPid),
	%% Terminate reasons differ depending on the protocol.
	{terminate, Reason, Req} = do_receive(terminate),
	case Reason of
		{error, closed} when Protocol =:= http -> ok;
		shutdown when Protocol =:= http2 -> ok
	end,
	{'DOWN', MRef, process, WsPid, normal} = do_receive('DOWN'),
	%% Confirm terminate/3 was called with a compacted Req.
	true = maps:is_key(path, Req),
	false = maps:is_key(headers, Req),
	ok.

websocket_terminate_req_filter(Config) ->
	doc("Receiving a close frame results in a terminate/3 call. "
		"A function can be given to filter the Req object."),
	ConnPid = gun_open(Config, #{http2_opts => #{notify_settings_changed => true}}),
	do_await_enable_connect_protocol(config(protocol, Config), ConnPid),
	StreamRef = gun:ws_upgrade(ConnPid, "/terminate?req_filter", [
		{<<"x-test-pid">>, pid_to_list(self())}
	]),
	{upgrade, [<<"websocket">>], _} = gun:await(ConnPid, StreamRef),
	{ws_pid, WsPid} = do_receive(ws_pid),
	MRef = monitor(process, WsPid),
	gun:ws_send(ConnPid, StreamRef, close),
	{terminate, remote, Req} = do_receive(terminate),
	{'DOWN', MRef, process, WsPid, normal} = do_receive('DOWN'),
	%% Confirm terminate/3 was called with a filtered Req.
	filtered = Req,
	ok.
