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

-module(http2_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [config/2]).
-import(ct_helper, [doc/1]).
-import(ct_helper, [get_remote_pid_tcp/1]).
-import(cowboy_test, [gun_open/1]).

all() ->
	%% @todo Add the socket_backend group once on Ranch 2.5 (inet_backend first).
	[{group, clear_no_parallel}, {group, clear}].

groups() ->
	NoParallel = [linger_timeout_stop_listener, linger_timeout_stop_listener_queued_data],
	%% On Windows the connection may stay open instead of
	%% being reset.
	NoWindows = case os:type() of
		{win32, _} -> [linger_timeout_system_message];
		_ -> []
	end,
	[
		%% cowboy:stop_listener can be slow when called many times
		%% in parallel so we must run these tests separately from the others.
		{clear_no_parallel, [], NoParallel},
		{clear, [parallel], ct_helper:all(?MODULE) -- (NoParallel ++ NoWindows)},
		%% These tests run against a listener using the socket backend.
		{socket_backend, [parallel], [linger_timeout_slow_client]}
	].

init_per_group(socket_backend, Config) ->
	[{inet_backend, socket}|Config];
init_per_group(_, Config) ->
	Config.

end_per_group(socket_backend, _) ->
	ok;
end_per_group(_, _) ->
	ok.

init_dispatch(_) ->
	cowboy_router:compile([{"localhost", [
		{"/", hello_h, []},
		{"/echo/:key", echo_h, []},
		{"/resp_iolist_body", resp_iolist_body_h, []},
		{"/streamed_result/:n/:interval", streamed_result_h, []},
		{"/inform", resp_invalid_headers_h, []},
		{"/reply_name", resp_invalid_headers_h, []},
		{"/reply_sp", resp_invalid_headers_h, []},
		{"/reply_del", resp_invalid_headers_h, []},
		{"/set_cookie", resp_invalid_headers_h, []},
		{"/set_cookie_bad", resp_invalid_headers_h, []},
		{"/set_cookie_bad_last", resp_invalid_headers_h, []},
		{"/reply", resp_invalid_headers_h, []},
		{"/stream_reply", resp_invalid_headers_h, []},
		{"/stream_trailers", resp_invalid_headers_h, []},
		{"/switch_protocol", resp_invalid_headers_h, []},
		{"/push", resp_invalid_headers_h, []},
		{"/resp/:key[/:arg]", resp_h, []}
	]}]).

%% Do a prior knowledge handshake (function originally copied from rfc7540_SUITE).
do_handshake(Config) ->
	do_handshake(#{}, Config).

do_handshake(Settings, Config) ->
	{ok, Socket} = gen_tcp:connect("localhost", config(port, Config),
		[binary, {active, false}|proplists:get_value(tcp_opts, Config, [])]),
	%% Send a valid preface.
	ok = gen_tcp:send(Socket, ["PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n", cow_http2:settings(Settings)]),
	%% Receive the server preface.
	{ok, << Len:24 >>} = gen_tcp:recv(Socket, 3, 1000),
	{ok, << 4:8, 0:40, SettingsPayload:Len/binary >>}
		= gen_tcp:recv(Socket, 6 + Len, 1000),
	%% Send the SETTINGS ack.
	ok = gen_tcp:send(Socket, cow_http2:settings_ack()),
	%% Receive the SETTINGS ack.
	{ok, << 0:24, 4:8, 1:8, 0:32 >>} = gen_tcp:recv(Socket, 9, 1000),
	{ok, Socket, cow_http2:parse_settings_payload(SettingsPayload)}.

hibernate(Config) ->
	doc("Ensure that we can enable hibernation for HTTP/1.1 connections."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		hibernate => true
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef1 = gun:get(ConnPid, "/"),
		StreamRef2 = gun:get(ConnPid, "/"),
		StreamRef3 = gun:get(ConnPid, "/"),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef1),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef2),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef3),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout(Config) ->
	doc("Terminate when the idle timeout is reached."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 1000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		timer:sleep(1000),
		%% Receive a GOAWAY frame back with NO_ERROR.
		{ok, << _:24, 7:8, _:72, 0:32 >>} = gen_tcp:recv(Socket, 17, 1000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_infinity(Config) ->
	doc("Ensure the idle_timeout option accepts the infinity value."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => infinity
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		timer:sleep(1000),
		%% Don't receive a GOAWAY frame.
		{error, timeout} = gen_tcp:recv(Socket, 17, 1000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_ping_without_request(Config) ->
	doc("PING frames do not postpone the idle timeout "
		"when no request is in progress."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 3000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		%% No request is in progress. Close is about 3300ms from the
		%% handshake. The last PING is earlier, so a reset on it misses
		%% this deadline.
		T0 = erlang:monotonic_time(millisecond),
		timer:sleep(800),
		ok = gen_tcp:send(Socket, cow_http2:ping(0)),
		{ok, <<_:24, 6:8, _:8, _:32, _:64>>} = gen_tcp:recv(Socket, 17, 1000),
		timer:sleep(800),
		ok = gen_tcp:send(Socket, cow_http2:ping(0)),
		{ok, <<_:24, 6:8, _:8, _:32, _:64>>} = gen_tcp:recv(Socket, 17, 1000),
		Wait = 4200 - (erlang:monotonic_time(millisecond) - T0),
		true = Wait > 0,
		{ok, <<_:24, 7:8, _:72, 0:32>>} = gen_tcp:recv(Socket, 17, Wait),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_continuation_without_request(Config) ->
	doc("An unfinished header block does not postpone the idle timeout."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 3000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		%% HEADERS without END_HEADERS. The stream does not exist yet.
		%% Close is about 3300ms from the handshake. The last frame is
		%% earlier, so a reset on it misses this deadline.
		T0 = erlang:monotonic_time(millisecond),
		ok = gen_tcp:send(Socket, <<0:24, 1:8, 0:9, 1:31>>),
		ok = gen_tcp:send(Socket, <<1:24, 9:8, 0:9, 1:31, 0>>),
		timer:sleep(800),
		ok = gen_tcp:send(Socket, <<1:24, 9:8, 0:9, 1:31, 0>>),
		timer:sleep(800),
		ok = gen_tcp:send(Socket, <<1:24, 9:8, 0:9, 1:31, 0>>),
		Wait = 4200 - (erlang:monotonic_time(millisecond) - T0),
		true = Wait > 0,
		{ok, <<_:24, 7:8, _:72, 0:32>>} = gen_tcp:recv(Socket, 17, Wait),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_ping_after_request(Config) ->
	doc("PING frames do not postpone the idle timeout "
		"after the last request has ended."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 3000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		{Block, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		T0 = erlang:monotonic_time(millisecond),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, iolist_to_binary(Block))),
		{ok, Resp} = gen_tcp:recv(Socket, 0, 1000),
		{_, _} = binary:match(Resp, <<"Hello world!">>),
		%% The response ended the stream. These PINGs must not keep it open.
		%% The last PING is well before 3000ms, so a reset on it misses
		%% the deadline below.
		timer:sleep(800),
		ok = gen_tcp:send(Socket, cow_http2:ping(0)),
		{ok, <<_:24, 6:8, _:8, _:32, _:64>>} = gen_tcp:recv(Socket, 17, 1000),
		timer:sleep(800),
		ok = gen_tcp:send(Socket, cow_http2:ping(0)),
		{ok, <<_:24, 6:8, _:8, _:32, _:64>>} = gen_tcp:recv(Socket, 17, 1000),
		Wait = 4200 - (erlang:monotonic_time(millisecond) - T0),
		true = Wait > 0,
		{ok, <<_:24, 7:8, _:72, 0:32>>} = gen_tcp:recv(Socket, 17, Wait),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_reset_with_request(Config) ->
	doc("Data received while a request is in progress postpones the idle timeout."),
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/", loop_handler_timeout_h, []}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch},
		idle_timeout => 1000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		{Block, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, iolist_to_binary(Block))),
		%% The handler stays up for 6s. The second PING is before the
		%% idle timeout. Its ack is read after that timeout, so the
		%% connection stayed up only because the PING reset it.
		ok = gen_tcp:send(Socket, cow_http2:ping(0)),
		timer:sleep(700),
		{ok, <<_:24, 6:8, _:8, _:32, _:64>>} = gen_tcp:recv(Socket, 17, 1000),
		ok = gen_tcp:send(Socket, cow_http2:ping(0)),
		timer:sleep(600),
		{ok, <<_:24, 6:8, _:8, _:32, _:64>>} = gen_tcp:recv(Socket, 17, 1000),
		{error, timeout} = gen_tcp:recv(Socket, 17, 200),
		{ok, <<_:24, 7:8, _:72, 0:32>>} = gen_tcp:recv(Socket, 17, 2000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_request_resets(Config) ->
	doc("Receiving a request resets an idle timeout that was already running."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 4000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		%% Most of the idle timeout has elapsed. The request must
		%% start a new period: the connection is still up well after
		%% the time that was left, then closes once that period ends.
		timer:sleep(3000),
		{Block, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, iolist_to_binary(Block))),
		timer:sleep(2500),
		{ok, Resp} = gen_tcp:recv(Socket, 0, 1000),
		{_, _} = binary:match(Resp, <<"Hello world!">>),
		{ok, <<_:24, 7:8, _:72, 0:32>>} = gen_tcp:recv(Socket, 17, 3000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_push_does_not_reset(Config) ->
	doc("A server push does not reset the idle timeout."),
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/", loop_handler_push_h, []}
	]}]),
	%% 3000ms idle period. The handler pushes at 2000ms.
	%% Restarting the timer there would keep the connection
	%% open past the deadline below.
	ProtoOpts = #{
		env => #{dispatch => Dispatch},
		idle_timeout => 3000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		{Block, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		%% Close is about 3300ms. The push is at 2000ms, so a reset
		%% there would close about 5300ms. Read the push before the
		%% close, then the GOAWAY before a reset would close.
		T0 = erlang:monotonic_time(millisecond),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, iolist_to_binary(Block))),
		PushAt = 2500 - (erlang:monotonic_time(millisecond) - T0),
		true = PushAt > 0,
		timer:sleep(PushAt),
		%% PUSH_PROMISE, then the pushed 404. A connection that dies
		%% before the push fails the first match.
		{ok, <<PromiseLen:24>>} = gen_tcp:recv(Socket, 3, 1000),
		{ok, <<5:8, _:8, _:32, _:PromiseLen/binary>>}
			= gen_tcp:recv(Socket, 6 + PromiseLen, 1000),
		{ok, <<HeadersLen:24>>} = gen_tcp:recv(Socket, 3, 1000),
		{ok, <<1:8, _:8, _:32, _:HeadersLen/binary>>}
			= gen_tcp:recv(Socket, 6 + HeadersLen, 1000),
		Wait = 4200 - (erlang:monotonic_time(millisecond) - T0),
		true = Wait > 0,
		{ok, <<_:24, 7:8, _:72, 0:32>>} = gen_tcp:recv(Socket, 17, Wait),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_on_send(Config) ->
	doc("Ensure the idle timeout is not reset when sending (by default)."),
	http_SUITE:do_idle_timeout_on_send(Config, http2).

idle_timeout_reset_on_send(Config) ->
	doc("Ensure the reset_idle_timeout_on_send results in the "
		"idle timeout resetting when sending ."),
	http_SUITE:do_idle_timeout_reset_on_send(Config, http2).

inactivity_timeout(Config) ->
	doc("Terminate when the inactivity timeout is reached."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		inactivity_timeout => 1000
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		receive after 1000 -> ok end,
		%% Receive a GOAWAY frame back with an INTERNAL_ERROR.
		{ok, << _:24, 7:8, _:72, 2:32 >>} = gen_tcp:recv(Socket, 17, 1000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

initial_connection_window_size(Config) ->
	doc("Confirm a WINDOW_UPDATE frame is sent when the configured "
		"connection window is larger than the default."),
	ConfiguredSize = 100000,
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		initial_connection_window_size => ConfiguredSize
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
		%% Send a valid preface.
		ok = gen_tcp:send(Socket, ["PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n", cow_http2:settings(#{})]),
		%% Receive the server preface.
		{ok, << Len:24 >>} = gen_tcp:recv(Socket, 3, 1000),
		{ok, << 4:8, 0:40, _:Len/binary >>} = gen_tcp:recv(Socket, 6 + Len, 1000),
		%% Receive a WINDOW_UPDATE frame incrementing the connection window to 100000.
		{ok, <<4:24, 8:8, 0:41, Size:31>>} = gen_tcp:recv(Socket, 13, 1000),
		ConfiguredSize = Size + 65535,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_inform(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/inform"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_inform_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/inform"),
		%% Gun rejects invalid response headers with a protocol_error stream error.
		{error,{stream_error,{stream_error,protocol_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_sp(Config) ->
	doc("Ensure a response header value that starts with SP "
		"is rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/reply_sp"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_del(Config) ->
	doc("Ensure a response header value containing DEL "
		"is rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/reply_del"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_set_cookie(Config) ->
	doc("Each set-cookie value is checked on its own."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid1 = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid1),
		StreamRef1 = gun:get(ConnPid1, "/set_cookie"),
		{response, nofin, 200, Headers} = gun:await(ConnPid1, StreamRef1),
		[<<"id=1; Path=/a b">>, <<"other=2">>] = lists:sort(
			[V || {<<"set-cookie">>, V} <- Headers]),
		gun:close(ConnPid1),
		ConnPid2 = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid2),
		StreamRef2 = gun:get(ConnPid2, "/set_cookie_bad"),
		{error, {stream_error, {stream_error, internal_error, _}}}
			= gun:await(ConnPid2, StreamRef2),
		gun:close(ConnPid2),
		ConnPid3 = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid3),
		StreamRef3 = gun:get(ConnPid3, "/set_cookie_bad_last"),
		{error, {stream_error, {stream_error, internal_error, _}}}
			= gun:await(ConnPid3, StreamRef3),
		gun:close(ConnPid3)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_set_cookie_string(Config) ->
	doc("A set-cookie value is a list of cookies. "
		"A character list or a non-iodata element is rejected."),
	Dispatch = cowboy_router:compile([{'_', []}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		stream_handlers => [stream_handler_set_cookie_string_h]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid1 = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid1),
		StreamRef1 = gun:get(ConnPid1, "/set_cookie_string"),
		{error, {stream_error, {stream_error, internal_error, _}}}
			= gun:await(ConnPid1, StreamRef1),
		gun:close(ConnPid1),
		ConnPid2 = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid2),
		StreamRef2 = gun:get(ConnPid2, "/set_cookie_bad_element"),
		{error, {stream_error, {stream_error, internal_error, _}}}
			= gun:await(ConnPid2, StreamRef2),
		gun:close(ConnPid2)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_name(Config) ->
	doc("Ensure a response header name that is not a lowercase token "
		"is rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/reply_name"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/reply"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/reply"),
		%% Gun rejects invalid response headers with a protocol_error stream error.
		{error,{stream_error,{stream_error,protocol_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_reply(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => error_terminate
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/stream_reply"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_reply_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/stream_reply"),
		%% Gun rejects invalid response headers with a protocol_error stream error.
		{error,{stream_error,{stream_error,protocol_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_trailers(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => error_terminate
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/stream_trailers", #{
			<<"te">> => <<"trailers">>
		}),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await_body(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_trailers_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/stream_trailers", #{
			<<"te">> => <<"trailers">>
		}),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef),
		%% Gun rejects invalid response headers with a protocol_error stream error.
		{error,{stream_error,{stream_error,protocol_error,_}}}
			= gun:await_body(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_switch_protocol(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/switch_protocol"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_switch_protocol_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/switch_protocol"),
		%% Gun rejects invalid response headers with a protocol_error stream error.
		{error,{stream_error,{stream_error,protocol_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_push(Config) ->
	doc("Ensure invalid response headers in push are rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/push"),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_push_ignore(Config) ->
	doc("Ensure invalid response headers in push are sent "
		"when allowed by configuration."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/push"),
		%% The pushed response doesn't go through because
		%% Gun rejects it as a protocol error.
		{response, _, 200, _} = gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_early_error(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		stream_handlers => [stream_handler_invalid_headers_h]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:headers(ConnPid, "TRACE", "/", []),
		{error,{stream_error,{stream_error,internal_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_early_error_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		invalid_response_headers => ignore,
		stream_handlers => [stream_handler_invalid_headers_h]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:headers(ConnPid, "TRACE", "/", []),
		%% Gun rejects invalid response headers with a protocol_error stream error.
		{error,{stream_error,{stream_error,protocol_error,_}}}
			= gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_authority_length_authority_pseudo_header(Config0) ->
	doc("Confirm the max_authority_length option correctly limits "
		"the length of the authority component in the :authority pseudo-header."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)},
		max_authority_length => 10
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		%% At limit.
		{ok, Socket1, _} = do_handshake(Config),
		Headers1 = [
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"example.co">>},
			{<<":path">>, <<"/">>}
		],
		{HeadersBlock1, _} = cow_hpack:encode(Headers1),
		ok = gen_tcp:send(Socket1, cow_http2:headers(1, fin, HeadersBlock1)),
		{ok, <<_:24, 1:8, _:40>>} = gen_tcp:recv(Socket1, 9, 6000),
		gen_tcp:close(Socket1),
		%% Over limit.
		{ok, Socket2, _} = do_handshake(Config),
		Headers2 = [
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"example.com">>},
			{<<":path">>, <<"/">>}
		],
		{HeadersBlock2, _} = cow_hpack:encode(Headers2),
		ok = gen_tcp:send(Socket2, cow_http2:headers(1, fin, HeadersBlock2)),
		{ok, <<_:24, 3:8, _:8, 1:32, 1:32>>} = gen_tcp:recv(Socket2, 13, 6000),
		gen_tcp:close(Socket2)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

authority_port(Config0) ->
	doc("Port 0 and an empty host with a port are rejected. "
		"Port 1 and 65535 and a bare empty authority are accepted."),
	ProtoOpts = #{env => #{dispatch => init_dispatch(Config0)}},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		do_authority_port(Config, [{<<":authority">>, <<"localhost:1">>}], headers),
		do_authority_port(Config, [{<<":authority">>, <<"localhost:65535">>}], headers),
		do_authority_port(Config, [{<<":authority">>, <<>>}], headers),
		do_authority_port(Config, [{<<":authority">>, <<"localhost:0">>}], rst),
		do_authority_port(Config, [{<<":authority">>, <<"localhost:65536">>}], rst),
		do_authority_port(Config, [{<<":authority">>, <<":1">>}], rst),
		do_authority_port(Config, [{<<":authority">>, <<":80">>}], rst),
		do_authority_port(Config, [{<<":authority">>, <<":65535">>}], rst),
		do_authority_port(Config, [{<<"host">>, <<"localhost:1">>}], headers),
		do_authority_port(Config, [{<<"host">>, <<"localhost:0">>}], rst),
		do_authority_port(Config, [{<<"host">>, <<":80">>}], rst),
		do_authority_port(Config, [{<<":authority">>, <<":80">>}, {<<"host">>, <<":80">>}], rst)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

do_authority_port(Config, Extra, Expect) ->
	{ok, Socket, _} = do_handshake(Config),
	Headers = [
		{<<":method">>, <<"GET">>},
		{<<":scheme">>, <<"http">>},
		{<<":path">>, <<"/">>}
		|Extra],
	{Block, _} = cow_hpack:encode(Headers),
	ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, Block)),
	case Expect of
		headers ->
			{ok, <<_:24, 1:8, _:40>>} = gen_tcp:recv(Socket, 9, 6000);
		rst ->
			{ok, <<_:24, 3:8, _:8, 1:32, 1:32>>}
				= gen_tcp:recv(Socket, 13, 6000)
	end,
	gen_tcp:close(Socket).

duplicate_host(Config0) ->
	doc("A request with more than one host field is rejected. "
		"One host field, alone or equal to :authority, is accepted."),
	ProtoOpts = #{env => #{dispatch => init_dispatch(Config0)}},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		do_authority_port(Config, [{<<"host">>, <<"localhost">>}], headers),
		do_authority_port(Config, [{<<":authority">>, <<"localhost">>}], headers),
		do_authority_port(Config, [{<<":authority">>, <<"localhost">>},
			{<<"host">>, <<"localhost">>}], headers),
		do_authority_port(Config, [{<<"host">>, <<"localhost">>},
			{<<"host">>, <<"localhost">>}], rst),
		do_authority_port(Config, [{<<"host">>, <<"localhost">>},
			{<<"host">>, <<"example.com">>}], rst),
		do_authority_port(Config, [{<<":authority">>, <<"localhost">>},
			{<<"host">>, <<"localhost">>},
			{<<"host">>, <<"localhost">>}], rst),
		do_authority_port(Config, [{<<":authority">>, <<"localhost">>},
			{<<"host">>, <<"localhost">>},
			{<<"x-test">>, <<"a">>},
			{<<"host">>, <<"example.com">>}], rst)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_authority_length_host_header(Config0) ->
	doc("Confirm the max_authority_length option correctly limits "
		"the length of the authority component in the host header."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)},
		max_authority_length => 10
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		%% At limit.
		{ok, Socket1, _} = do_handshake(Config),
		Headers1 = [
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":path">>, <<"/">>},
			{<<"host">>, <<"example.co">>}
		],
		{HeadersBlock1, _} = cow_hpack:encode(Headers1),
		ok = gen_tcp:send(Socket1, cow_http2:headers(1, fin, HeadersBlock1)),
		{ok, <<_:24, 1:8, _:40>>} = gen_tcp:recv(Socket1, 9, 6000),
		gen_tcp:close(Socket1),
		%% Over limit.
		{ok, Socket2, _} = do_handshake(Config),
		Headers2 = [
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":path">>, <<"/">>},
			{<<"host">>, <<"example.com">>}
		],
		{HeadersBlock2, _} = cow_hpack:encode(Headers2),
		ok = gen_tcp:send(Socket2, cow_http2:headers(1, fin, HeadersBlock2)),
		{ok, <<_:24, 3:8, _:8, 1:32, 1:32>>} = gen_tcp:recv(Socket2, 13, 6000),
		gen_tcp:close(Socket2)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

linger_timeout_slow_client(Config) ->
	doc("Data still queued for sending when the linger timeout expires "
		"must reach clients that read slowly, including the data left "
		"in the kernel buffers after the connection process exits."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [Opt || Opt = {inet_backend, _} <- Config]
		++ [{port, 0}, {sndbuf, 212992}, {high_watermark, 64000000}], #{
			env => #{dispatch => init_dispatch(Config)},
			linger_timeout => 100
		}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 2147483647},
			[{port, Port}, {tcp_opts, [{recbuf, 4096}]}|Config]),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		%% Send a request followed by a GOAWAY frame. The server
		%% closes the connection once the whole response is queued.
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/resp/stream_body/large">>}
		]),
		ok = gen_tcp:send(Socket, [
			cow_http2:window_update(2147483647 - 65535),
			cow_http2:headers(1, fin, HeadersBlock),
			cow_http2:goaway(1, no_error, <<>>)
		]),
		%% Only start reading after the linger timeout has expired. With
		%% the socket backend the connection process is still sending.
		case proplists:get_value(inet_backend, Config, inet) of
			inet -> ok = http_SUITE:do_wait_for_linger_loop(ConnPid);
			socket -> ok
		end,
		timer:sleep(1000),
		true = is_process_alive(ConnPid),
		%% Read until the connection process has handed all the data
		%% to the kernel. How much data the kernel buffers can hold
		%% depends on the system so we do not assume a size. The
		%% connection process then exits without waiting for the
		%% client to read the rest of the data.
		RecvUntilSent = fun RecvUntilSent(Acc) ->
			case http_SUITE:do_is_send_queue_empty(ConnPid) of
				true ->
					Acc;
				false ->
					case gen_tcp:recv(Socket, 0, 10000) of
						{ok, Bin} ->
							RecvUntilSent(<<Acc/binary, Bin/binary>>);
						%% The client may read everything before the process is seen in the loop.
						{error, closed} ->
							Acc
					end
			end
		end,
		Data0 = RecvUntilSent(<<>>),
		receive {'DOWN', MRef, process, ConnPid, _} -> ok after 5000 -> error(timeout) end,
		Recv = fun Recv(Acc) ->
			case gen_tcp:recv(Socket, 0, 1000) of
				{ok, Bin} -> Recv(<<Acc/binary, Bin/binary>>);
				{error, closed} -> Acc;
				%% The socket was already seen closed in RecvUntilSent.
				{error, enotconn} -> Acc
			end
		end,
		Data = Recv(<<>>),
		%% The whole response body was received.
		DataSize = fun DataSize(<<>>, Acc) ->
				Acc;
			DataSize(Bin, Acc) ->
				case cow_http2:parse(Bin) of
					{ok, {data, 1, _, Body, _}, Rest} -> DataSize(Rest, Acc + byte_size(Body));
					{ok, _, Rest} -> DataSize(Rest, Acc)
				end
		end,
		true = (byte_size(Data) > 0) orelse (DataSize(Data0, 0) =:= 4000000),
		4000000 = DataSize(<<Data0/binary, Data/binary>>, 0)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

linger_timeout_stop_listener(Config) ->
	doc("The connection process must keep waiting for queued data to be "
		"sent when the listener is stopped during the linger loop, until "
		"it gets killed once the Ranch shutdown timeout expires."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, #{
		socket_opts => [{port, 0}, {sndbuf, 4096}, {high_watermark, 64000000}],
		shutdown => 1000
	}, #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => 100
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	{ok, Socket, _} = do_handshake(#{initial_window_size => 2147483647},
		[{port, Port}, {tcp_opts, [{recbuf, 4096}]}|Config]),
	[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
	%% Send a request followed by a GOAWAY frame. The server
	%% closes the connection once the whole response is queued.
	{HeadersBlock, _} = cow_hpack:encode([
		{<<":method">>, <<"GET">>},
		{<<":scheme">>, <<"http">>},
		{<<":authority">>, <<"localhost">>},
		{<<":path">>, <<"/resp/stream_body/large">>}
	]),
	ok = gen_tcp:send(Socket, [
		cow_http2:window_update(2147483647 - 65535),
		cow_http2:headers(1, fin, HeadersBlock),
		cow_http2:goaway(1, no_error, <<>>)
	]),
	ok = http_SUITE:do_wait_for_linger_loop(ConnPid),
	%% The client does not read. The connection process waits for the
	%% data to be sent until the Ranch shutdown timeout expires, well
	%% before the default send_timeout.
	{Time, ok} = timer:tc(cowboy, stop_listener, [?FUNCTION_NAME]),
	true = Time >= 1000000,
	true = Time < 5000000.

linger_timeout_stop_listener_queued_data(Config) ->
	doc("When the listener is stopped, data still queued for sending must "
		"reach clients that read it, without waiting past the Ranch shutdown "
		"timeout for clients that do not, including when the response is "
		"still being sent."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, #{
		socket_opts => [{port, 0}, {sndbuf, 4096}, {high_watermark, 64000000}],
		shutdown => 3000
	}, #{
		env => #{dispatch => init_dispatch(Config)},
		goaway_initial_timeout => 100,
		linger_timeout => 1500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	Request = fun(Path) ->
		{ok, Socket, _} = do_handshake(#{initial_window_size => 2147483647},
			[{port, Port}, {tcp_opts, [{recbuf, 4096}]}|Config]),
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, Path}
		]),
		ok = gen_tcp:send(Socket, [
			cow_http2:window_update(2147483647 - 65535),
			cow_http2:headers(1, fin, HeadersBlock)
		]),
		%% Receive the HEADERS frame.
		{ok, << Len:24, 1:8, _:40 >>} = gen_tcp:recv(Socket, 9, 1000),
		{ok, _} = gen_tcp:recv(Socket, Len, 1000),
		Socket
	end,
	%% The slow client's response is still being sent when the listener is
	%% stopped. The slow client does not read.
	_ = Request(<<"/resp/stream_body/large_delayed_fin">>),
	[SlowPid] = ranch:procs(?FUNCTION_NAME, connections),
	%% The fast client's response is queued and the connection
	%% process is in the linger loop when the listener is stopped.
	Fast = Request(<<"/resp/stream_body/large">>),
	ok = gen_tcp:send(Fast, cow_http2:goaway(1, no_error, <<>>)),
	[FastPid] = ranch:procs(?FUNCTION_NAME, connections) -- [SlowPid],
	ok = http_SUITE:do_wait_for_linger_loop(FastPid),
	Self = self(),
	_ = spawn_link(fun() ->
		Self ! {stop_listener, timer:tc(cowboy, stop_listener, [?FUNCTION_NAME])}
	end),
	%% The fast client reads the whole response.
	Recv = fun Recv(Acc) ->
		case gen_tcp:recv(Fast, 0, 5000) of
			{ok, Bin} -> Recv(<<Acc/binary, Bin/binary>>);
			{error, closed} -> Acc
		end
	end,
	DataSize = fun DataSize(<<>>, Acc) ->
			Acc;
		DataSize(Bin, Acc) ->
			case cow_http2:parse(Bin) of
				{ok, {data, 1, _, Body, _}, Rest} -> DataSize(Rest, Acc + byte_size(Body));
				{ok, _, Rest} -> DataSize(Rest, Acc)
			end
	end,
	4000000 = DataSize(Recv(<<>>), 0),
	%% The linger timeout still applies to the slow client's connection.
	ok = http_SUITE:do_wait_for_linger_loop(SlowPid),
	%% The connection process waits for the data queued for the slow
	%% client to be sent until it gets killed once the Ranch shutdown
	%% timeout expires, well before the default send_timeout.
	receive
		{stop_listener, {Time, ok}} ->
			true = Time >= 3000000,
			true = Time < 7000000
	after 10000 ->
		error(timeout)
	end.

linger_timeout_system_message(Config) ->
	doc("The connection process must handle system messages while "
		"waiting for queued data to be sent, without extending the deadline."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}, {sndbuf, 4096},
			{high_watermark, 64000000}, {send_timeout, 3000}], #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => 100
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 2147483647},
			[{port, Port}, {tcp_opts, [{recbuf, 4096}]}|Config]),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		%% Send a request followed by a GOAWAY frame. The server
		%% closes the connection once the whole response is queued.
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/resp/stream_body/large">>}
		]),
		ok = gen_tcp:send(Socket, [
			cow_http2:window_update(2147483647 - 65535),
			cow_http2:headers(1, fin, HeadersBlock),
			cow_http2:goaway(1, no_error, <<>>)
		]),
		%% The linger timeout expires while the client is not reading.
		ok = http_SUITE:do_wait_for_linger_loop(ConnPid),
		timer:sleep(300),
		_ = sys:get_state(ConnPid, 1000),
		%% Keep sending system messages until the connection process
		%% gives up about send_timeout after the linger timeout expired.
		%% The deadline would never be reached if they extended it.
		SysLoop = fun
			SysLoop(0) ->
				error(timeout);
			SysLoop(N) ->
				receive
					{'DOWN', MRef, process, ConnPid, _} ->
						ok
				after 200 ->
					_ = catch sys:get_state(ConnPid, 1000),
					SysLoop(N - 1)
				end
		end,
		ok = SysLoop(45),
		{error, closed} = gen_tcp:recv(Socket, 4000000, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

linger_timeout_system_terminate(Config) ->
	doc("The connection process must exit with the same reason as outside "
		"the linger loop when sys:terminate/2 is called during the linger loop."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => infinity
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		%% Send a request followed by a GOAWAY frame. The server
		%% closes the connection once the response is queued.
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, [
			cow_http2:headers(1, fin, HeadersBlock),
			cow_http2:goaway(1, no_error, <<>>)
		]),
		ok = http_SUITE:do_wait_for_linger_loop(ConnPid),
		ok = sys:terminate(ConnPid, ?FUNCTION_NAME),
		receive
			{'DOWN', MRef, process, ConnPid, {shutdown, {stop, {exit, ?FUNCTION_NAME}, _}}} ->
				ok
		after 1000 ->
			error(timeout)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

linger_timeout_system_terminate_queued_data(Config) ->
	doc("When sys:terminate/2 is called before the linger loop, the "
		"connection process must still wait for queued data to be sent "
		"up to send_timeout after the linger timeout expired."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}, {sndbuf, 4096},
			{high_watermark, 64000000}, {send_timeout, 2000}], #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => 100
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 2147483647},
			[{port, Port}, {tcp_opts, [{recbuf, 4096}]}|Config]),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/resp/stream_body/large_delayed_fin">>}
		]),
		ok = gen_tcp:send(Socket, [
			cow_http2:window_update(2147483647 - 65535),
			cow_http2:headers(1, fin, HeadersBlock)
		]),
		%% Receive the HEADERS frame.
		{ok, << Len:24, 1:8, _:40 >>} = gen_tcp:recv(Socket, 9, 1000),
		{ok, _} = gen_tcp:recv(Socket, Len, 1000),
		MRef = monitor(process, ConnPid),
		%% The response is still being sent and the client does not read.
		ok = sys:terminate(ConnPid, shutdown),
		ok = http_SUITE:do_wait_for_linger_loop(ConnPid),
		%% The connection process keeps waiting for the data to be sent
		%% after the linger timeout expired.
		receive
			{'DOWN', MRef, process, ConnPid, _} -> error(down)
		after 1000 ->
			ok
		end,
		%% It gives up about send_timeout after the linger timeout expired.
		receive
			{'DOWN', MRef, process, ConnPid, _} -> ok
		after 3000 ->
			error(timeout)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_frame_size_sent(Config) ->
	doc("Confirm that frames sent by Cowboy are limited in size "
		"by the max_frame_size_sent configuration value."),
	MaxFrameSize = 20000,
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		max_frame_size_sent => MaxFrameSize
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake(#{max_frame_size => MaxFrameSize + 10000},
			[{port, Port}|Config]),
		%% Send a request with a 30000 bytes body.
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"POST">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>}, %% @todo Correct port number.
			{<<":path">>, <<"/echo/read_body">>}
		]),
		ok = gen_tcp:send(Socket, [
			cow_http2:headers(1, nofin, HeadersBlock),
			cow_http2:data(1, nofin, <<0:16384/unit:8>>),
			cow_http2:data(1, fin, <<0:13616/unit:8>>)
		]),
		%% Receive a HEADERS frame as a response.
		{ok, << SkipLen:24, 1:8, _:8, 1:32 >>} = case gen_tcp:recv(Socket, 9, 1000) of
			%% We received a WINDOW_UPDATE first. Skip it and the next.
			{ok, <<4:24, 8:8, 0:40>>} ->
				{ok, _} = gen_tcp:recv(Socket, 4 + 13, 1000),
				gen_tcp:recv(Socket, 9, 1000);
			Res ->
				Res
		end,
		{ok, _} = gen_tcp:recv(Socket, SkipLen, 6000),
		%% The DATA frames following must have lengths of 20000
		%% and then 10000 due to the limit.
		{ok, <<20000:24, 0:8, _:40, _:20000/unit:8>>} = gen_tcp:recv(Socket, 20009, 6000),
		{ok, <<10000:24, 0:8, _:40, _:10000/unit:8>>} = gen_tcp:recv(Socket, 10009, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_headers(Config0) ->
	doc("Confirm that headers received by Cowboy are limited in number "
		"by the max_headers configuration value."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)},
		max_headers => 10000,
		%% 10000 small fields exceed the default list size.
		max_header_list_size => infinity
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		%% Sending exactly 10000 headers.
		{ok, Socket1, _} = do_handshake(Config),
		Headers1 = [
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
			|lists:duplicate(9996, {<<"user-agent">>, <<"ct">>})
		],
		{HeadersBlock1, _} = cow_hpack:encode(Headers1),
		ok = gen_tcp:send(Socket1, cow_http2:headers(1, fin, HeadersBlock1)),
		%% Success: we get a response back.
		{ok, <<_:24, 1:8, _:40>>} = gen_tcp:recv(Socket1, 9, 6000),
		gen_tcp:close(Socket1),
		%% Sending 10001 headers, above the limit.
		{ok, Socket2, _} = do_handshake(Config),
		Headers2 = [
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
			|lists:duplicate(9997, {<<"user-agent">>, <<"ct">>})
		],
		{HeadersBlock2, _} = cow_hpack:encode(Headers2),
		ok = gen_tcp:send(Socket2, cow_http2:headers(1, fin, HeadersBlock2)),
		%% Receive an ENHANCE_YOUR_CALM connection error.
		{ok, <<_:24, 7:8, _:72, 11:32>>} = gen_tcp:recv(Socket2, 17, 6000),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_header_list_size(Config0) ->
	doc("An oversized header list resets the stream and the connection "
		"stays usable. (RFC9113 6.5.2)"),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)}
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, #{max_header_list_size := 32768}} = do_handshake(Config),
		Value = binary:copy(<<$a>>, 4000),
		Headers = [
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		],
		%% Sending eight copies of a 4000-byte user-agent, within 32768.
		{HeadersBlock1, State1} = cow_hpack:encode(
			Headers ++ lists:duplicate(8, {<<"user-agent">>, Value}),
			cow_hpack:init(), #{huffman => false}),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, HeadersBlock1)),
		%% Success: we get a response back.
		{ok, << HdrLen:24, 1:8, _:8, 1:32 >>} = gen_tcp:recv(Socket, 9, 6000),
		{ok, _} = gen_tcp:recv(Socket, HdrLen, 6000),
		{ok, << DataLen:24, 0:8, _:40 >>} = gen_tcp:recv(Socket, 9, 6000),
		{ok, _} = gen_tcp:recv(Socket, DataLen, 6000),
		%% Sending nine copies, above the limit.
		{HeadersBlock2, State2} = cow_hpack:encode(
			Headers ++ lists:duplicate(9, {<<"user-agent">>, Value}),
			State1, #{huffman => false}),
		ok = gen_tcp:send(Socket, cow_http2:headers(3, fin, HeadersBlock2)),
		%% Receive an ENHANCE_YOUR_CALM stream error.
		{ok, << _:24, 3:8, _:8, 3:32, 11:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		%% A normal request still gets a response.
		{HeadersBlock3, _} = cow_hpack:encode(Headers, State2,
			#{huffman => false}),
		ok = gen_tcp:send(Socket, cow_http2:headers(5, fin, HeadersBlock3)),
		{ok, << _:24, 1:8, _:40 >>} = gen_tcp:recv(Socket, 9, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_header_list_size_at(Config0) ->
	doc("A header list of exactly max_header_list_size is accepted."),
	%% :method GET, :scheme http, :path / and :authority localhost: 174.
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)},
		max_header_list_size => 174
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, #{max_header_list_size := 174}} = do_handshake(Config),
		{Encoded, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin,
			iolist_to_binary(Encoded))),
		{ok, << _:24, 1:8, _:40 >>} = gen_tcp:recv(Socket, 9, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_header_list_size_above(Config0) ->
	doc("A header list one octet above max_header_list_size resets the stream."),
	%% :method GET, :scheme http, :path / and :authority localhost: 174.
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)},
		max_header_list_size => 173
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, #{max_header_list_size := 173}} = do_handshake(Config),
		{Encoded, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin,
			iolist_to_binary(Encoded))),
		{ok, << _:24, 3:8, _:8, 1:32, 11:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_header_list_size_infinity(Config0) ->
	doc("infinity disables the header list size limit and omits the setting."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)},
		max_header_list_size => infinity
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, Settings} = do_handshake(Config),
		false = maps:is_key(max_header_list_size, Settings),
		%% Sending nine copies of a 4000-byte user-agent, above 32768.
		Value = binary:copy(<<$a>>, 4000),
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
			|lists:duplicate(9, {<<"user-agent">>, Value})
		], cow_hpack:init(), #{huffman => false}),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, HeadersBlock)),
		%% Success: we get a response back.
		{ok, << _:24, 1:8, _:40 >>} = gen_tcp:recv(Socket, 9, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

refused_stream_data_window_fill(Config0) ->
	doc("DATA on a refused request does not run the connection window out."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)},
		max_concurrent_streams => 0
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, #{max_concurrent_streams := 0}} = do_handshake(Config),
		{Req, _} = cow_hpack:encode([
			{<<":method">>, <<"POST">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, nofin, Req)),
		{ok, << _:24, 3:8, _:8, 1:32, 7:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		Frame = binary:copy(<<$a>>, 16384),
		%% Two frames leave the window at 32767, still above the payload.
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		ok = gen_tcp:send(Socket, cow_http2:headers(3, fin, Req)),
		{ok, << _:24, 3:8, _:8, 3:32, 7:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		%% Remaining window is 16383. This frame crosses Flow + Increment.
		%% The update is the default margin plus one byte.
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		{ok, << 4:24, 8:8, 0:8, 0:32, 65536:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		ok = gen_tcp:send(Socket, cow_http2:headers(5, fin, Req)),
		{ok, << _:24, 3:8, _:8, 5:32, 7:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

stopping_stream_data_window(Config0) ->
	doc("DATA while a stream is stopping fills the connection window and the server updates it."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)}
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		%% The response body cannot be sent until the client opens the stream window.
		{ok, Socket, _} = do_handshake(#{initial_window_size => 0}, Config),
		{Req, _} = cow_hpack:encode([
			{<<":method">>, <<"POST">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, nofin, Req)),
		{ok, << Len:24, 1:8, 4:8, 1:32 >>} = gen_tcp:recv(Socket, 9, 6000),
		{ok, _} = gen_tcp:recv(Socket, Len, 6000),
		{error, timeout} = gen_tcp:recv(Socket, 9, 1000),
		Frame = binary:copy(<<$a>>, 16384),
		%% Two frames leave the window at 32767, still above the payload.
		ok = gen_tcp:send(Socket, [
			cow_http2:data(1, nofin, Frame),
			cow_http2:data(1, nofin, Frame)
		]),
		{error, timeout} = gen_tcp:recv(Socket, 13, 1000),
		%% These two use the remaining 32767 and exhaust the default window.
		ok = gen_tcp:send(Socket, [
			cow_http2:data(1, nofin, Frame),
			cow_http2:data(1, nofin, binary:copy(<<$a>>, 16383))
		]),
		%% The third frame crosses Flow + Increment.
		%% The update is the default margin plus one byte.
		{ok, << 4:24, 8:8, 0:8, 0:32, 65536:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		%% The response body can now be sent. The unread request is reset.
		ok = gen_tcp:send(Socket, cow_http2:window_update(1, 12)),
		{ok, << 12:24, 0:8, 1:8, 1:32, "Hello world!" >>} = gen_tcp:recv(Socket, 21, 6000),
		{ok, << _:24, 3:8, _:8, 1:32, 0:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

goaway_push_drains_below_buffer_max(Config0) ->
	doc("Draining a pushed body below the stream buffer max after GOAWAY "
		"must not crash the connection."),
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/push", push_goaway_h, []},
		{"/blob", push_goaway_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		max_stream_buffer_size => 200,
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 0}, Config),
		{Req, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/push">>},
			{<<"x-test">>, list_to_binary(pid_to_list(self()))}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, Req)),
		receive pushed_body -> ok end,
		%% The body is queued. GOAWAY then drops the push from Streams.
		ok = do_await_ping_ack(Socket),
		ok = gen_tcp:send(Socket, cow_http2:goaway(0, no_error, <<>>)),
		%% Send one frame. The remainder stays queued under the max.
		ok = gen_tcp:send(Socket, cow_http2:window_update(2, 16384)),
		ok = do_await_ping_ack(Socket),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

do_await_ping_ack(Socket) ->
	ok = gen_tcp:send(Socket, cow_http2:ping(0)),
	do_await_ping_ack(Socket, gen_tcp:recv(Socket, 9, 2000)).

do_await_ping_ack(Socket, {ok, <<Len:24, 6:8, 1:8, 0:32>>}) ->
	{ok, _} = gen_tcp:recv(Socket, Len, 2000),
	ok;
do_await_ping_ack(Socket, {ok, <<Len:24, _:8, _:8, _:32>>}) ->
	{ok, _} = gen_tcp:recv(Socket, Len, 2000),
	do_await_ping_ack(Socket, gen_tcp:recv(Socket, 9, 2000));
do_await_ping_ack(_, Other) ->
	error(Other).

early_reset_data_window(Config0) ->
	doc("DATA that drops the window after an early reset fills it."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config0)}
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, _} = do_handshake(Config),
		{Req, _} = cow_hpack:encode([
			{<<":method">>, <<"POST">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>},
			{<<"host">>, <<"other">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, nofin, Req)),
		%% host does not match :authority. The stream never reserved flow.
		{ok, << _:24, 3:8, _:8, 1:32, 1:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		Frame = binary:copy(<<$a>>, 16384),
		%% Two frames leave the window at 32767, still above the payload.
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		{Next, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(3, fin, Next)),
		{ok, << HLen3:24, 1:8, 4:8, 3:32 >>} = gen_tcp:recv(Socket, 9, 6000),
		{ok, _} = gen_tcp:recv(Socket, HLen3, 6000),
		{ok, << 12:24, 0:8, 1:8, 3:32, "Hello world!" >>} = gen_tcp:recv(Socket, 21, 6000),
		%% Remaining window is 16383. This frame crosses Flow + Increment.
		%% The update is the default margin plus one byte.
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		{ok, << 4:24, 8:8, 0:8, 0:32, 65536:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		ok = gen_tcp:send(Socket, cow_http2:headers(5, fin, Next)),
		{ok, << HLen5:24, 1:8, 4:8, 5:32 >>} = gen_tcp:recv(Socket, 9, 6000),
		{ok, _} = gen_tcp:recv(Socket, HLen5, 6000),
		{ok, << 12:24, 0:8, 1:8, 5:32, "Hello world!" >>} = gen_tcp:recv(Socket, 21, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

connect_nofin_data_window(Config0) ->
	doc("DATA after an unimplemented CONNECT fills the window."),
	ProtoOpts = #{env => #{dispatch => init_dispatch(Config0)}},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	Config = [{port, Port}|Config0],
	try
		{ok, Socket, _} = do_handshake(Config),
		{Connect, _} = cow_hpack:encode([
			{<<":method">>, <<"CONNECT">>},
			{<<":authority">>, <<"localhost:80">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, nofin, Connect)),
		{ok, << CLen:24, 1:8, _:8, 1:32 >>} = gen_tcp:recv(Socket, 9, 6000),
		{ok, CBlock} = gen_tcp:recv(Socket, CLen, 6000),
		{CHeaders, _} = cow_hpack:decode(CBlock),
		{<<":status">>, <<"501">>} = lists:keyfind(<<":status">>, 1, CHeaders),
		{ok, << _:24, 3:8, _:8, 1:32, 0:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		Frame = binary:copy(<<$a>>, 16384),
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		{Next, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		]),
		ok = gen_tcp:send(Socket, cow_http2:headers(3, fin, Next)),
		{ok, << NLen:24, 1:8, 4:8, 3:32 >>} = gen_tcp:recv(Socket, 9, 6000),
		{ok, _} = gen_tcp:recv(Socket, NLen, 6000),
		{ok, << 12:24, 0:8, 1:8, 3:32, "Hello world!" >>} = gen_tcp:recv(Socket, 21, 6000),
		ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, Frame)),
		{ok, << 4:24, 8:8, 0:8, 0:32, 65536:32 >>} = gen_tcp:recv(Socket, 13, 6000),
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

persistent_term_router(Config) ->
	doc("The router can retrieve the routes from persistent_term storage."),
	persistent_term:put(?FUNCTION_NAME, init_dispatch(Config)),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => {persistent_term, ?FUNCTION_NAME}}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		{ok, http2} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/"),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

preface_timeout_infinity(Config) ->
	doc("Ensure infinity for preface_timeout is accepted."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		preface_timeout => infinity
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		Pid = get_remote_pid_tcp(Socket),
		Ref = erlang:monitor(process, Pid),
		receive
			{'DOWN', Ref, process, Pid, Reason} ->
				error(Reason)
		after 1000 ->
			gen_tcp:close(Socket)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

resp_iolist_body(Config) ->
	doc("Regression test when response bodies are iolists that "
		"include improper lists, empty lists and empty binaries. "
		"The original issue failed to split the body into frames properly."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)}
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		Ref = gun:get(ConnPid, "/resp_iolist_body"),
		{response, nofin, 200, RespHeaders} = gun:await(ConnPid, Ref),
		{_, BinLen} = lists:keyfind(<<"content-length">>, 1, RespHeaders),
		Len = binary_to_integer(BinLen),
		{ok, RespBody} = gun:await_body(ConnPid, Ref),
		Len = iolist_size(RespBody),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

settings_timeout_infinity(Config) ->
	doc("Ensure infinity for settings_timeout is accepted."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		settings_timeout => infinity
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket, _} = do_handshake([{port, Port}|Config]),
		Pid = get_remote_pid_tcp(Socket),
		Ref = erlang:monitor(process, Pid),
		receive
			{'DOWN', Ref, process, Pid, Reason} ->
				error(Reason)
		after 1000 ->
			gen_tcp:close(Socket)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

graceful_shutdown_connection(Config) ->
	doc("Check that ongoing requests are handled before gracefully shutting down a connection."),
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/delay_hello", delay_hello_h,
			#{delay => 500, notify_received => self()}}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch}
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		Ref = gun:get(ConnPid, "/delay_hello"),
		%% Make sure the request is received.
		receive {request_received, <<"/delay_hello">>} -> ok end,
		%% Tell the connection to shutdown while the handler is working.
		[CowboyConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		monitor(process, CowboyConnPid),
		ok = sys:terminate(CowboyConnPid, goaway),
		%% Check that the response is sent to the client before the
		%% connection goes down.
		{response, nofin, 200, _RespHeaders} = gun:await(ConnPid, Ref),
		{ok, RespBody} = gun:await_body(ConnPid, Ref),
		<<"Hello world!">> = iolist_to_binary(RespBody),
		%% Check that the connection is gone soon afterwards. (The exit
		%% reason is supposed to be 'goaway' as passed to
		%% sys:terminate/2, but it is {shutdown, closed}.)
		receive
			{'DOWN', _, process, CowboyConnPid, _Reason} ->
				ok
		end,
		[] = ranch:procs(?FUNCTION_NAME, connections),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

graceful_shutdown_timeout(Config) ->
	doc("Check that a connection is closed when gracefully shutting down times out."),
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/long_delay_hello", delay_hello_h,
			#{delay => 10000, notify_received => self()}}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch},
		goaway_initial_timeout => 200,
		goaway_complete_timeout => 500
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
		Ref = gun:get(ConnPid, "/long_delay_hello"),
		%% Make sure the request is received.
		receive {request_received, <<"/long_delay_hello">>} -> ok end,
		%% Tell the connection to shutdown while the handler is working.
		[CowboyConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		monitor(process, CowboyConnPid),
		ok = sys:terminate(CowboyConnPid, goaway),
		%% Check that connection didn't wait for the slow handler.
		{error, {stream_error, closed}} = gun:await(ConnPid, Ref),
		%% Check that the connection is gone. (The exit reason is
		%% supposed to be 'goaway' as passed to sys:terminate/2, but it
		%% is {shutdown, {stop, {exit, goaway}, 'Graceful shutdown timed
		%% out.'}}.)
		receive
			{'DOWN', _, process, CowboyConnPid, _Reason} ->
				ok
		after 100 ->
		       error(still_alive)
		end,
		[] = ranch:procs(?FUNCTION_NAME, connections),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

graceful_shutdown_listener(Config) ->
	doc("Check that connections are shut down gracefully when stopping a listener."),
	TransOpts = #{
		socket_opts => [{port, 0}],
		shutdown => 1000 %% Shorter timeout to make the test case faster.
	},
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/delay_hello", delay_hello_h,
			#{delay => 500, notify_received => self()}}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch}
	},
	{ok, Listener} = cowboy:start_clear(?FUNCTION_NAME, TransOpts, ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
	Ref = gun:get(ConnPid, "/delay_hello"),
	%% Shutdown listener while the handlers are working.
	receive {request_received, <<"/delay_hello">>} -> ok end,
	ListenerMonitorRef = monitor(process, Listener),
	%% Note: This call does not complete quickly and will
	%% prevent other cowboy:stop_listener/1 calls to complete.
	ok = cowboy:stop_listener(?FUNCTION_NAME),
	receive
		{'DOWN', ListenerMonitorRef, process, Listener, _Reason} ->
			ok
	end,
	%% Check that the request is handled before shutting down.
	{response, nofin, 200, _RespHeaders} = gun:await(ConnPid, Ref),
	{ok, RespBody} = gun:await_body(ConnPid, Ref),
	<<"Hello world!">> = iolist_to_binary(RespBody),
	gun:close(ConnPid).

graceful_shutdown_listener_timeout(Config) ->
	doc("Check that connections are shut down when gracefully stopping a listener times out."),
	TransOpts = #{
		socket_opts => [{port, 0}],
		shutdown => 1000 %% Shorter timeout to make the test case faster.
	},
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/long_delay_hello", delay_hello_h,
			#{delay => 10000, notify_received => self()}}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch},
		goaway_initial_timeout => 200,
		goaway_complete_timeout => 500
	},
	{ok, Listener} = cowboy:start_clear(?FUNCTION_NAME, TransOpts, ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	ConnPid = gun_open([{type, tcp}, {protocol, http2}, {port, Port}|Config]),
	Ref = gun:get(ConnPid, "/long_delay_hello"),
	%% Shutdown listener while the handlers are working.
	receive {request_received, <<"/long_delay_hello">>} -> ok end,
	ListenerMonitorRef = monitor(process, Listener),
	%% Note: This call does not complete quickly and will
	%% prevent other cowboy:stop_listener/1 calls to complete.
	ok = cowboy:stop_listener(?FUNCTION_NAME),
	receive
		{'DOWN', ListenerMonitorRef, process, Listener, _Reason} ->
			ok
	end,
	%% Check that the slow request is aborted.
	{error, {stream_error, closed}} = gun:await(ConnPid, Ref),
	gun:close(ConnPid).

send_timeout_close(Config) ->
	doc("Check that connections are closed on send timeout."),
	TransOpts = #{
		socket_opts => [
			{port, 0},
			{send_timeout, 100},
			{send_timeout_close, true},
			{sndbuf, 10}
		]
	},
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/endless", loop_handler_endless_h, #{delay => 100}}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch},
		idle_timeout => infinity
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, TransOpts, ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		%% Connect a client that sends a request and waits indefinitely.
		{ok, ClientSocket, _} = do_handshake([{port, Port},
			{tcp_opts, [{recbuf, 10}, {buffer, 10}, {active, false}]}|Config]),
		{HeadersBlock, _} = cow_hpack:encode([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"http">>},
			{<<":authority">>, <<"localhost">>}, %% @todo Correct port number.
			{<<":path">>, <<"/endless">>},
			{<<"x-test-pid">>, pid_to_list(self())}
		]),
		ok = gen_tcp:send(ClientSocket, [
			cow_http2:headers(1, fin, HeadersBlock),
			%% Greatly increase the window to make sure we don't run
			%% out of space before we get send timeouts.
			cow_http2:window_update(10000000),
			cow_http2:window_update(1, 10000000)
		]),
		%% Wait for the handler to start then get its pid,
		%% the remote connection's pid and socket.
		StreamPid = receive
			{Self, StreamPid0, init} when Self =:= self() ->
				StreamPid0
		after 1000 ->
			error(timeout)
		end,
		ServerPid = ct_helper:get_remote_pid_tcp(ClientSocket),
		{links, ServerLinks} = process_info(ServerPid, links),
		[ServerSocket] = [PidOrPort || PidOrPort <- ServerLinks, is_port(PidOrPort)],
		%% Poll the socket repeatedly until it is closed by the server.
		WaitClosedFun =
			fun F(T) when T =< 0 ->
					error({status, prim_inet:getstatus(ServerSocket)});
				F(T) ->
					Snooze = 100,
					case inet:sockname(ServerSocket) of
						{error, _} ->
							timer:sleep(Snooze);
						{ok, _} ->
							timer:sleep(Snooze),
							F(T - Snooze)
					end
			end,
		ok = WaitClosedFun(2000),
		false = erlang:is_process_alive(StreamPid),
		false = erlang:is_process_alive(ServerPid),
		gen_tcp:close(ClientSocket)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

connection_buffer_full_off_on_rst(_Config) ->
	doc("Resetting a stream whose queued DATA drops the connection "
		"buffer under its max clears the alarm for a stream that is "
		"under its own max."),
	Ref = ?FUNCTION_NAME,
	{ok, _} = cowboy:start_clear(Ref, [{port, 0}], #{
		max_connection_buffer_size => 200,
		max_stream_buffer_size => 100000,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/", buffer_alarm_h, self()}
		]}])}
	}),
	Port = ranch:get_port(Ref),
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 0},
			[{port, Port}]),
		%% A and B are open. Their bodies will sit in the send buffer.
		{A, Enc} = do_buffer_alarm_open(Socket, 1, cow_hpack:init(), fin),
		{B, _} = do_buffer_alarm_open(Socket, 3, Enc, fin),
		%% 150 then 150. The second crosses the connection max of 200.
		A ! {send, self(), binary:copy(<<$a>>, 150)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		A ! {send, self(), binary:copy(<<$a>>, 150)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		%% B is under its stream max and blocks on the connection alarm.
		B ! {send, self(), binary:copy(<<$b>>, 50)},
		receive sent -> error(continued) after 500 -> ok end,
		%% Discard A's queue. B must be acked with no window update.
		ok = gen_tcp:send(Socket, cow_http2:rst_stream(1, cancel)),
		receive sent -> ok after 1000 -> error(alarm_timeout) end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(Ref)
	end.

connection_buffer_full_off_skips_full_stream(_Config) ->
	doc("A stream still over its own max stays blocked when a reset "
		"brings the connection buffer back under its max."),
	Ref = ?FUNCTION_NAME,
	{ok, _} = cowboy:start_clear(Ref, [{port, 0}], #{
		max_connection_buffer_size => 300,
		max_stream_buffer_size => 100,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/", buffer_alarm_h, self()}
		]}])}
	}),
	Port = ranch:get_port(Ref),
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 0},
			[{port, Port}]),
		{A, Enc} = do_buffer_alarm_open(Socket, 1, cow_hpack:init(), fin),
		{B, _} = do_buffer_alarm_open(Socket, 3, Enc, fin),
		%% B crosses its stream max of 100. The chunk is acked.
		B ! {send, self(), binary:copy(<<$b>>, 150)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		%% A crosses the connection max of 300.
		A ! {send, self(), binary:copy(<<$a>>, 200)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		%% B is still over its stream max, so the connection off must not resume it.
		B ! {send, self(), binary:copy(<<$b>>, 10)},
		receive sent -> error(continued) after 500 -> ok end,
		ok = gen_tcp:send(Socket, cow_http2:rst_stream(1, cancel)),
		receive sent -> error(resumed) after 500 -> ok end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(Ref)
	end.

connection_buffer_full_off_on_trailer_reject(_Config) ->
	doc("Rejecting trailers that drop queued DATA clears the connection "
		"buffer alarm for a stream under its own max."),
	%% The four request pseudo-headers are 174. Trailers must be larger.
	Ref = ?FUNCTION_NAME,
	{ok, _} = cowboy:start_clear(Ref, [{port, 0}], #{
		max_connection_buffer_size => 200,
		max_stream_buffer_size => 100000,
		max_header_list_size => 174,
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/", buffer_alarm_h, self()}
		]}])}
	}),
	Port = ranch:get_port(Ref),
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 0},
			[{port, Port}]),
		%% A stays open so the client can send trailers.
		{A, Enc1} = do_buffer_alarm_open(Socket, 1, cow_hpack:init(), nofin),
		{B, Enc2} = do_buffer_alarm_open(Socket, 3, Enc1, fin),
		A ! {send, self(), binary:copy(<<$a>>, 150)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		A ! {send, self(), binary:copy(<<$a>>, 150)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		B ! {send, self(), binary:copy(<<$b>>, 50)},
		receive sent -> error(continued) after 500 -> ok end,
		%% 7 + 200 + 32 is over the header list limit of 174.
		{TrailerBlock, _} = cow_hpack:encode([
			{<<"trailer">>, binary:copy(<<$t>>, 200)}
		], Enc2),
		ok = gen_tcp:send(Socket, cow_http2:headers(1, fin, TrailerBlock)),
		{ok, << _:24, 3:8, _:8, 1:32, 11:32 >>} = gen_tcp:recv(Socket, 13, 1000),
		receive sent -> ok after 1000 -> error(alarm_timeout) end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(Ref)
	end.

connection_buffer_full_off_once(_Config) ->
	doc("A stream error that drops queued DATA sends connection_buffer_full off once."),
	Ref = ?FUNCTION_NAME,
	{ok, _} = cowboy:start_clear(Ref, [{port, 0}], #{
		max_connection_buffer_size => 200,
		max_stream_buffer_size => 100000,
		stream_handlers => [buffer_alarm_off_h, cowboy_stream_h],
		alarm_pid => self(),
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/", buffer_alarm_h, self()}
		]}])}
	}),
	Port = ranch:get_port(Ref),
	try
		{ok, Socket, _} = do_handshake(#{initial_window_size => 0},
			[{port, Port}]),
		{A, Enc} = do_buffer_alarm_open(Socket, 1, cow_hpack:init(), fin),
		{B, _} = do_buffer_alarm_open(Socket, 3, Enc, fin),
		A ! {send, self(), binary:copy(<<$a>>, 150)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		A ! {send, self(), binary:copy(<<$a>>, 150)},
		receive sent -> ok after 1000 -> error(send_timeout) end,
		B ! {send, self(), binary:copy(<<$b>>, 50)},
		receive sent -> error(continued) after 500 -> ok end,
		%% DATA on a half-closed stream. The machine keeps the queued DATA.
		ok = gen_tcp:send(Socket, cow_http2:data(1, fin, <<"x">>)),
		{ok, << _:24, 3:8, _:8, 1:32, 5:32 >>} = gen_tcp:recv(Socket, 13, 1000),
		receive sent -> ok after 1000 -> error(alarm_timeout) end,
		receive {alarm_off, _} -> ok end,
		receive {alarm_off, _} -> error(alarm_twice) after 1000 -> ok end,
		gen_tcp:close(Socket)
	after
		cowboy:stop_listener(Ref)
	end.

do_buffer_alarm_open(Socket, StreamID, Enc0, IsFin) ->
	Headers = [
		{<<":method">>, <<"GET">>},
		{<<":scheme">>, <<"http">>},
		{<<":authority">>, <<"localhost">>},
		{<<":path">>, <<"/">>}
	],
	{Block, Enc} = cow_hpack:encode(Headers, Enc0),
	ok = gen_tcp:send(Socket, cow_http2:headers(StreamID, IsFin, Block)),
	{ok, << Len:24, 1:8, _:8, StreamID:32 >>} = gen_tcp:recv(Socket, 9, 1000),
	{ok, _} = gen_tcp:recv(Socket, Len, 1000),
	receive
		{ready, Pid} -> {Pid, Enc}
	after 1000 ->
		error(ready_timeout)
	end.
