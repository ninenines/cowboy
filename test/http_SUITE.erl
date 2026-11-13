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

-module(http_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [config/2]).
-import(ct_helper, [doc/1]).
-import(ct_helper, [get_remote_pid_tcp/1]).
-import(cowboy_test, [gun_open/1]).
-import(cowboy_test, [gun_down/1]).
-import(cowboy_test, [raw_open/1]).
-import(cowboy_test, [raw_send/2]).
-import(cowboy_test, [raw_recv_head/1]).
-import(cowboy_test, [raw_recv_rest/3]).
-import(cowboy_test, [raw_recv/3]).
-import(cowboy_test, [raw_expect_recv/2]).

-include_lib("stdlib/include/assert.hrl").

all() ->
	%% @todo Add the socket_backend group once on Ranch 2.5 (inet_backend first).
	[{group, clear_no_parallel}, {group, clear}].

groups() ->
	NoParallel = [graceful_shutdown_listener, linger_timeout_stop_listener,
		linger_timeout_stop_listener_queued_data],
	%% On Windows the connection may stay open instead of
	%% being reset.
	NoWindows = case os:type() of
		{win32, _} -> [linger_timeout_slow_client_deadline, linger_timeout_system_message];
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
init_per_group(Name, Config) ->
	cowboy_test:init_http(Name, #{
		env => #{dispatch => init_dispatch(Config)}
	}, Config).

end_per_group(socket_backend, _) ->
	ok;
end_per_group(Name, _) ->
	cowboy:stop_listener(Name).

init_dispatch(_) ->
	cowboy_router:compile([{"localhost", [
		{"/", hello_h, []},
		{"/delay_hello", delay_hello_h, #{delay => 1000, notify_received => self()}},
		{"/echo/:key", echo_h, []},
		{"/resp/:key[/:arg]", resp_h, []},
		{"/set_options/:key", set_options_h, []},
		{"/streamed_result/:n/:interval", streamed_result_h, []}
	]}]).

chunked_false(Config) ->
	doc("Confirm the option chunked => false disables chunked "
		"transfer-encoding for HTTP/1.1 connections."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		chunked => false
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /resp/stream_reply2/200 HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		Data = raw_recv_head(Client),
		%% Cowboy always advertises itself as HTTP/1.1.
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{Headers, Rest} = cow_http:parse_headers(Rest0),
		false = lists:keyfind(<<"content-length">>, 1, Headers),
		false = lists:keyfind(<<"transfer-encoding">>, 1, Headers),
		Bits = 8000000 - bit_size(Rest),
		raw_expect_recv(Client, <<0:Bits>>),
		{error, closed} = raw_recv(Client, 1, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

chunked_false_head(Config) ->
	doc("A HEAD response without a content-length does not close "
		"the connection when chunked transfer-encoding is disabled."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		chunked => false
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, [
			"HEAD /resp/stream_reply2/200 HTTP/1.1\r\n"
			"Host: localhost\r\n"
			"\r\n"]),
		{'HTTP/1.1', 200, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{Headers, <<>>} = cow_http:parse_headers(Rest),
		false = lists:keyfind(<<"content-length">>, 1, Headers),
		false = lists:keyfind(<<"transfer-encoding">>, 1, Headers),
		false = lists:keyfind(<<"connection">>, 1, Headers),
		ok = raw_send(Client, [
			"GET / HTTP/1.1\r\n"
			"Host: localhost\r\n"
			"\r\n"]),
		{'HTTP/1.1', 200, _, Rest2} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, Body} = cow_http:parse_headers(Rest2),
		<<"Hello world!">> = raw_recv_rest(Client, 12, Body)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

chunked_one_byte_at_a_time(Config) ->
	doc("Confirm that chunked transfer-encoding works when "
		"the body is received one byte at a time."),
	Body = list_to_binary(io_lib:format("~p", [lists:seq(1, 100)])),
	ChunkedBody = iolist_to_binary(do_chunked_body(50, Body, [])),
	Client = raw_open(Config),
	ok = raw_send(Client,
		"POST /echo/read_body HTTP/1.1\r\n"
		"Host: localhost\r\n"
		"Transfer-encoding: chunked\r\n\r\n"),
	_ = [begin
		raw_send(Client, <<C>>),
		timer:sleep(1)
	end || <<C>> <= ChunkedBody],
	Data = raw_recv_head(Client),
	{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
	{_, Rest} = cow_http:parse_headers(Rest0),
	RestSize = byte_size(Rest),
	<<Rest:RestSize/binary, Expect/bits>> = Body,
	raw_expect_recv(Client, Expect).

chunked_one_chunk_at_a_time(Config) ->
	doc("Confirm that chunked transfer-encoding works when "
		"the body is received one chunk at a time."),
	Body = list_to_binary(io_lib:format("~p", [lists:seq(1, 100)])),
	Chunks = do_chunked_body(50, Body, []),
	Client = raw_open(Config),
	ok = raw_send(Client,
		"POST /echo/read_body HTTP/1.1\r\n"
		"Host: localhost\r\n"
		"Transfer-encoding: chunked\r\n\r\n"),
	_ = [begin
		raw_send(Client, Chunk),
		timer:sleep(10)
	end || Chunk <- Chunks],
	Data = raw_recv_head(Client),
	{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
	{_, Rest} = cow_http:parse_headers(Rest0),
	RestSize = byte_size(Rest),
	<<Rest:RestSize/binary, Expect/bits>> = Body,
	raw_expect_recv(Client, Expect).

chunked_split_delay_in_chunk_body(Config) ->
	doc("Confirm that chunked transfer-encoding works when "
		"the body is received with a delay inside the chunks."),
	Body = list_to_binary(io_lib:format("~p", [lists:seq(1, 100)])),
	Chunks = do_chunked_body(50, Body, []),
	Client = raw_open(Config),
	ok = raw_send(Client,
		"POST /echo/read_body HTTP/1.1\r\n"
		"Host: localhost\r\n"
		"Transfer-encoding: chunked\r\n\r\n"),
	_ = [begin
		case Chunk of
			<<"0\r\n\r\n">> ->
				raw_send(Client, Chunk);
			_ ->
				[Size, ChunkBody, <<>>] = binary:split(Chunk, <<"\r\n">>, [global]),
				PartASize = rand:uniform(byte_size(ChunkBody)),
				<<PartA:PartASize/binary, PartB/binary>> = ChunkBody,
				raw_send(Client, [Size, <<"\r\n">>, PartA]),
				timer:sleep(10),
				raw_send(Client, [PartB, <<"\r\n">>])
		end
	end || Chunk <- Chunks],
	Data = raw_recv_head(Client),
	{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
	{_, Rest} = cow_http:parse_headers(Rest0),
	RestSize = byte_size(Rest),
	<<Rest:RestSize/binary, Expect/bits>> = Body,
	raw_expect_recv(Client, Expect).

chunked_split_delay_in_chunk_crlf(Config) ->
	doc("Confirm that chunked transfer-encoding works when "
		"the body is received with a delay inside the chunks end CRLF."),
	Body = list_to_binary(io_lib:format("~p", [lists:seq(1, 100)])),
	Chunks = do_chunked_body(50, Body, []),
	Client = raw_open(Config),
	ok = raw_send(Client,
		"POST /echo/read_body HTTP/1.1\r\n"
		"Host: localhost\r\n"
		"Transfer-encoding: chunked\r\n\r\n"),
	_ = [begin
		Len = byte_size(Chunk) - (rand:uniform(2) - 1),
		<<Begin:Len/binary, End/binary>> = Chunk,
		raw_send(Client, Begin),
		timer:sleep(10),
		raw_send(Client, End)
	end || Chunk <- Chunks],
	Data = raw_recv_head(Client),
	{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
	{_, Rest} = cow_http:parse_headers(Rest0),
	RestSize = byte_size(Rest),
	<<Rest:RestSize/binary, Expect/bits>> = Body,
	raw_expect_recv(Client, Expect).

do_chunked_body(_, <<>>, Acc) ->
	lists:reverse([cow_http_te:last_chunk()|Acc]);
do_chunked_body(ChunkSize0, Data, Acc) ->
	ChunkSize = min(byte_size(Data), ChunkSize0),
	<<Chunk:ChunkSize/binary, Rest/binary>> = Data,
	do_chunked_body(ChunkSize, Rest,
		[iolist_to_binary(cow_http_te:chunk(Chunk))|Acc]).

chunked_trailers_skip(Config) ->
	doc("Confirm that request trailers are skipped and another "
		"request can be sent on the same connection."),
	Client = raw_open(Config),
	ok = raw_send(Client,
		"POST /echo/read_body HTTP/1.1\r\n"
		"Host: localhost\r\n"
		"Transfer-Encoding: chunked\r\n"
		"Trailer: x-foo\r\n"
		"\r\n"
		"5\r\nHello\r\n"
		"0\r\n"
		"X-Foo: bar\r\n"
		"\r\n"),
	Data = raw_recv_head(Client),
	{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
	{_, Rest} = cow_http:parse_headers(Rest0),
	RestSize = byte_size(Rest),
	<<Rest:RestSize/binary, Expect/bits>> = <<"Hello">>,
	raw_expect_recv(Client, Expect),
	%% Second request/response on the same connection.
	ok = raw_send(Client,
		"GET / HTTP/1.1\r\n"
		"Host: localhost\r\n"
		"\r\n"),
	Data2 = raw_recv_head(Client),
	{'HTTP/1.1', 200, _, _} = cow_http:parse_status_line(Data2),
	ok.

chunked_trailers_skip_limit(Config) ->
	doc("Confirm that the trailer size limit is enforced and "
		"results in a 400 error and the closing of the connection."),
	Client = raw_open(Config),
	Large = binary:copy(<<"a">>, 5000),
	ok = raw_send(Client, [
		"POST /delay_hello HTTP/1.1\r\n"
		"Host: localhost\r\n"
		"Transfer-Encoding: chunked\r\n"
		"\r\n"
		"0\r\n"
		"X-Foo: ", Large
	]),
	Data = raw_recv_head(Client),
	{'HTTP/1.1', 400, _, _} = cow_http:parse_status_line(Data),
	{error, closed} = raw_recv(Client, 0, 1000).

disable_http1_tls(Config) ->
	doc("Ensure that we can disable HTTP/1.1 over TLS (force HTTP/2)."),
	TlsOpts = ct_helper:get_certs_from_ets(),
	{ok, _} = cowboy:start_tls(?FUNCTION_NAME, TlsOpts ++ [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		alpn_default_protocol => http2
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket} = ssl:connect("localhost", Port,
			[binary, {active, false}|TlsOpts]),
		%% ALPN was not negotiated but we're still over HTTP/2.
		{error, protocol_not_negotiated} = ssl:negotiated_protocol(Socket),
		%% Send a valid preface.
		ok = ssl:send(Socket, [
			"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n",
			cow_http2:settings(#{})]),
		%% Receive the server preface.
		{ok, << Len:24 >>} = ssl:recv(Socket, 3, 1000),
		{ok, << 4:8, 0:40, _:Len/binary >>} = ssl:recv(Socket, 6 + Len, 1000),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

disable_http2_prior_knowledge(Config) ->
	doc("Ensure that we can disable prior knowledge HTTP/2 upgrade."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		protocols => [http]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
		%% Send a valid preface.
		ok = gen_tcp:send(Socket, [
			"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n",
			cow_http2:settings(#{})]),
		{ok, <<"HTTP/1.1 501">>} = gen_tcp:recv(Socket, 12, 1000),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

disable_http2_upgrade(Config) ->
	doc("Ensure that we can disable HTTP/1.1 upgrade to HTTP/2."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		protocols => [http]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
		%% Send a valid preface.
		ok = gen_tcp:send(Socket, [
			"GET / HTTP/1.1\r\n"
			"Host: localhost\r\n"
			"Connection: Upgrade, HTTP2-Settings\r\n"
			"Upgrade: h2c\r\n"
			"HTTP2-Settings: ", base64:encode(cow_http2:settings_payload(#{})), "\r\n",
			"\r\n"]),
		{ok, <<"HTTP/1.1 200">>} = gen_tcp:recv(Socket, 12, 1000),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

hibernate(Config) ->
	doc("Ensure that we can enable hibernation for HTTP/1.1 connections."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		hibernate => true
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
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

http10_keepalive_false(Config) ->
	doc("Confirm the option http10_keepalive => false disables keep-alive "
		"completely for HTTP/1.0 connections."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		http10_keepalive => false
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Keepalive = "GET / HTTP/1.0\r\nhost: localhost\r\nConnection: keep-alive\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Keepalive),
		Data = raw_recv_head(Client),
		%% Cowboy always advertises itself as HTTP/1.1.
		{'HTTP/1.1', 200, _, Rest} = cow_http:parse_status_line(Data),
		{Headers, _} = cow_http:parse_headers(Rest),
		{_, <<"close">>} = lists:keyfind(<<"connection">>, 1, Headers),
		ok = raw_send(Client, Keepalive),
		try raw_recv_head(Client) of
			_ -> error(not_closed)
		catch _:_ ->
			closed
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_read_body(Config) ->
	doc("Ensure the idle_timeout drops connections when the "
		"connection is idle too long reading the request body."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 60000,
		idle_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		_StreamRef = gun:post(ConnPid, "/echo/read_body",
			#{<<"content-length">> => <<"12">>}),
		{error, {down, {shutdown, closed}}} = gun:await(ConnPid, undefined, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_read_body_pipeline(Config) ->
	doc("Ensure the idle_timeout drops connections when the "
		"connection is idle too long reading the request body."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 60000,
		idle_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		StreamRef1 = gun:get(ConnPid, "/"),
		StreamRef2 = gun:get(ConnPid, "/"),
		_StreamRef3 = gun:post(ConnPid, "/echo/read_body",
			#{<<"content-length">> => <<"12">>}),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef1),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef2),
		{error, {down, {shutdown, closed}}} = gun:await(ConnPid, undefined, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_skip_body(Config) ->
	doc("Ensure the idle_timeout drops connections when the "
		"connection is idle too long skipping the request body."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 60000,
		idle_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		StreamRef = gun:post(ConnPid, "/",
			#{<<"content-length">> => <<"12">>}),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef),
		{error, {down, {shutdown, closed}}} = gun:await(ConnPid, undefined, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_infinity(Config) ->
	doc("Ensure the idle_timeout option accepts the infinity value."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => infinity
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		timer:sleep(500),
		#{socket := Socket} = gun:info(ConnPid),
		Pid = get_remote_pid_tcp(Socket),
		_ = gun:post(ConnPid, "/echo/read_body",
			[{<<"content-type">>, <<"text/plain">>}]),
		Ref = erlang:monitor(process, Pid),
		receive
			{'DOWN', Ref, process, Pid, Reason} ->
				error(Reason)
		after 1000 ->
			gun:close(ConnPid)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_on_send(Config) ->
	doc("Ensure the idle timeout is not reset when sending (by default)."),
	do_idle_timeout_on_send(Config, http).

%% Also used by http2_SUITE.
do_idle_timeout_on_send(Config, Protocol) ->
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 1000
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, Protocol}, {port, Port}|Config]),
		{ok, Protocol} = gun:await_up(ConnPid),
		timer:sleep(500),
		#{socket := Socket} = gun:info(ConnPid),
		Pid = get_remote_pid_tcp(Socket),
		StreamRef = gun:get(ConnPid, "/streamed_result/10/250"),
		Ref = erlang:monitor(process, Pid),
		receive
			{gun_response, ConnPid, StreamRef, nofin, _Status, _Headers} ->
				do_idle_timeout_recv_loop(Ref, Pid, ConnPid, StreamRef, false)
		after 2000 ->
		      error(timeout)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

idle_timeout_reset_on_send(Config) ->
	doc("Ensure the reset_idle_timeout_on_send results in the "
		"idle timeout resetting when sending ."),
	do_idle_timeout_reset_on_send(Config, http).

%% Also used by http2_SUITE.
do_idle_timeout_reset_on_send(Config, Protocol) ->
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 1000,
		reset_idle_timeout_on_send => true
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, Protocol}, {port, Port}|Config]),
		{ok, Protocol} = gun:await_up(ConnPid),
		timer:sleep(500),
		#{socket := Socket} = gun:info(ConnPid),
		Pid = get_remote_pid_tcp(Socket),
		StreamRef = gun:get(ConnPid, "/streamed_result/10/250"),
		Ref = erlang:monitor(process, Pid),
		receive
			{gun_response, ConnPid, StreamRef, nofin, _Status, _Headers} ->
				do_idle_timeout_recv_loop(Ref, Pid, ConnPid, StreamRef, true)
		after 2000 ->
		      error(timeout)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

do_idle_timeout_recv_loop(Ref, Pid, ConnPid, StreamRef, ExpectCompletion) ->
	receive
		{gun_data, ConnPid, StreamRef, nofin, _Data} ->
			do_idle_timeout_recv_loop(Ref, Pid, ConnPid, StreamRef, ExpectCompletion);
		{gun_data, ConnPid, StreamRef, fin, _Data} when ExpectCompletion ->
			gun:close(ConnPid);
		{gun_data, ConnPid, StreamRef, fin, _Data} ->
			gun:close(ConnPid),
			error(completed);
		{'DOWN', Ref, process, Pid, _} when ExpectCompletion ->
			gun:close(ConnPid),
			error(exited);
		{'DOWN', Ref, process, Pid, _} ->
			 ok
	after 2000 ->
	      error(timeout)
	end.

invalid_response_headers_inform(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/inform", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /inform HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = cow_http:parse_headers(Rest),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_inform_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/inform", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /inform HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 100, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		?assertError(function_clause, cow_http:parse_headers(Rest),
			"Invalid header goes through."),
		{'HTTP/1.1', 200, _, _} = cow_http:parse_status_line(raw_recv_head(Client)),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_sp(Config) ->
	doc("Ensure a response header value that starts with SP "
		"is rejected by default."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/reply_sp", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /reply_sp HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = cow_http:parse_headers(Rest),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_set_cookie(Config) ->
	doc("Each set-cookie value is checked on its own."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/set_cookie", resp_invalid_headers_h, []},
		{"/set_cookie_bad", resp_invalid_headers_h, []},
		{"/set_cookie_bad_last", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client1 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client1,
			"GET /set_cookie HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 200, _, Rest1} = cow_http:parse_status_line(raw_recv_head(Client1)),
		{_, _} = binary:match(Rest1, <<"set-cookie: id=1; Path=/a b\r\n">>),
		{_, _} = binary:match(Rest1, <<"set-cookie: other=2\r\n">>),
		Client2 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client2,
			"GET /set_cookie_bad HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest2} = cow_http:parse_status_line(raw_recv_head(Client2)),
		{_, _} = cow_http:parse_headers(Rest2),
		Client3 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client3,
			"GET /set_cookie_bad_last HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest3} = cow_http:parse_status_line(raw_recv_head(Client3)),
		{_, _} = cow_http:parse_headers(Rest3),
		ok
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
		Client1 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client1,
			"GET /set_cookie_string HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest1} = cow_http:parse_status_line(raw_recv_head(Client1)),
		{_, _} = cow_http:parse_headers(Rest1),
		Client2 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client2,
			"GET /set_cookie_bad_element HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest2} = cow_http:parse_status_line(raw_recv_head(Client2)),
		{_, _} = cow_http:parse_headers(Rest2),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_del(Config) ->
	doc("Ensure a response header value containing DEL "
		"is rejected by default."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/reply_del", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /reply_del HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = cow_http:parse_headers(Rest),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_name(Config) ->
	doc("HTTP/1 sends an uppercase response header name."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/reply_name", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /reply_name HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 200, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = binary:match(Rest, <<"X-Test: value\r\n">>),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_name(Config) ->
	doc("HTTP/1 allows a one-character token and rejects a name that is not a token."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/reply_name_x", resp_invalid_headers_h, []},
		{"/reply_name_colon", resp_invalid_headers_h, []},
		{"/reply_name_empty", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client1 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client1,
			"GET /reply_name_x HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 200, _, Rest1} = cow_http:parse_status_line(raw_recv_head(Client1)),
		{_, _} = binary:match(Rest1, <<"X: value\r\n">>),
		Client2 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client2,
			"GET /reply_name_colon HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest2} = cow_http:parse_status_line(raw_recv_head(Client2)),
		{_, _} = cow_http:parse_headers(Rest2),
		Client3 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client3,
			"GET /reply_name_empty HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest3} = cow_http:parse_status_line(raw_recv_head(Client3)),
		{_, _} = cow_http:parse_headers(Rest3),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_status(Config) ->
	doc("A binary status must be three digits, one space and a reason-phrase."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/status_empty", resp_invalid_headers_h, []},
		{"/status_phrase", resp_invalid_headers_h, []},
		{"/status_inject", resp_invalid_headers_h, []},
		{"/status_short", resp_invalid_headers_h, []},
		{"/status_del", resp_invalid_headers_h, []},
		{"/status_stream", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client1 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client1,
			"GET /status_empty HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 200, <<>>, _} = cow_http:parse_status_line(raw_recv_head(Client1)),
		Client2 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client2,
			"GET /status_phrase HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 200, <<"OK\t", 128>>, _} =
			cow_http:parse_status_line(raw_recv_head(Client2)),
		Client3 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client3,
			"GET /status_inject HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest3} = cow_http:parse_status_line(raw_recv_head(Client3)),
		{Headers3, _} = cow_http:parse_headers(Rest3),
		false = lists:keymember(<<"x-injected">>, 1, Headers3),
		Client4 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client4,
			"GET /status_short HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, _} = cow_http:parse_status_line(raw_recv_head(Client4)),
		Client5 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client5,
			"GET /status_del HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, _} = cow_http:parse_status_line(raw_recv_head(Client5)),
		Client6 = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client6,
			"GET /status_stream HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, _} = cow_http:parse_status_line(raw_recv_head(Client6)),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_status_early_error(Config) ->
	doc("An early error replaces a bad binary status with 500."),
	Dispatch = cowboy_router:compile([{'_', []}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		stream_handlers => [stream_handler_invalid_status_h]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, "TRACE / HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{Headers, _} = cow_http:parse_headers(Rest),
		false = lists:keymember(<<"x-injected">>, 1, Headers)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_status_inform(Config) ->
	doc("An informational response with a bad binary status is a 500."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/status_inform", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client,
			"GET /status_inform HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{Headers, _} = cow_http:parse_headers(Rest),
		false = lists:keymember(<<"x-injected">>, 1, Headers)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/reply", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /reply HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = cow_http:parse_headers(Rest),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_reply_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/reply", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /reply HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 200, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		?assertError(function_clause, cow_http:parse_headers(Rest),
			"Invalid header goes through.")
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_reply(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/stream_reply", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => error_terminate
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /stream_reply HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = cow_http:parse_headers(Rest),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_reply_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/stream_reply", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /stream_reply HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 200, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		?assertError(function_clause, cow_http:parse_headers(Rest),
			"Invalid header goes through.")
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_trailers(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/stream_trailers", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => error_terminate
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /stream_trailers HTTP/1.1\r\nhost: localhost\r\n"
			"te: trailers\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(raw_recv_head(Client)),
		{Headers, <<>>} = cow_http:parse_headers(Rest0),
		{_, _} = lists:keyfind(<<"trailer">>, 1, Headers),
		{ok, <<"2\r\nOK\r\n">>} = raw_recv(Client, 0, 1000),
		%% Connection should be closed without trailers.
		{error, closed} = raw_recv(Client, 0, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_stream_trailers_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/stream_trailers", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /stream_trailers HTTP/1.1\r\nhost: localhost\r\n"
			"te: trailers\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(raw_recv_head(Client)),
		{Headers, <<>>} = cow_http:parse_headers(Rest0),
		{_, _} = lists:keyfind(<<"trailer">>, 1, Headers),
		{ok, <<"2\r\nOK\r\n">>} = raw_recv(Client, 0, 1000),
		{ok, Rest1} = raw_recv(Client, 0, 1000),
		?assertError(function_clause, cow_http:parse_headers(Rest1),
			"Invalid header goes through.")
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_switch_protocol(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/switch_protocol", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /switch_protocol HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 500, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = cow_http:parse_headers(Rest),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_switch_protocol_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	Dispatch = cowboy_router:compile([{'_', [
		{"/switch_protocol", resp_invalid_headers_h, []}
	]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => ignore
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /switch_protocol HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 101, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		?assertError(function_clause, cow_http:parse_headers(Rest),
			"Invalid header goes through.")
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_early_error(Config) ->
	doc("Ensure invalid response headers are rejected by default."),
	Dispatch = cowboy_router:compile([{'_', []}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		stream_handlers => [stream_handler_invalid_headers_h]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "TRACE / HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		%% We sent the initial response, ignoring the
		%% modified response from stream handlers.
		{'HTTP/1.1', 501, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		{_, _} = cow_http:parse_headers(Rest),
		ok
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

invalid_response_headers_early_error_ignore(Config) ->
	doc("Ensure invalid response headers are sent "
		"when allowed by configuration."),
	Dispatch = cowboy_router:compile([{'_', []}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		invalid_response_headers => ignore,
		stream_handlers => [stream_handler_invalid_headers_h]
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "TRACE /switch_protocol HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		{'HTTP/1.1', 501, _, Rest} = cow_http:parse_status_line(raw_recv_head(Client)),
		?assertError(function_clause, cow_http:parse_headers(Rest),
			"Invalid header goes through.")
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

linger_timeout_0_slow_client(Config) ->
	doc("The connection must be closed immediately, discarding "
		"the data still queued for sending, when linger_timeout is 0."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME,
			[{port, 0}, {sndbuf, 4096}, {high_watermark, 64000000}], #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => 0
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
		timer:sleep(100),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		ok = raw_send(Client, "GET /resp/stream_body/large HTTP/1.0\r\nhost: localhost\r\n\r\n"),
		%% The connection process would otherwise wait for
		%% the default send_timeout of 30 seconds.
		receive {'DOWN', MRef, process, ConnPid, _} -> ok after 5000 -> error(timeout) end,
		{error, closed} = raw_recv(Client, 4000000, 1000)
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
		Client = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
		ok = raw_send(Client, "GET /resp/stream_body/large HTTP/1.0\r\nhost: localhost\r\n\r\n"),
		timer:sleep(100),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		%% Only start reading after the linger timeout has expired. With
		%% the socket backend the connection process is still sending.
		timer:sleep(1000),
		Data = raw_recv_head(Client),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{_, Rest} = cow_http:parse_headers(Rest0),
		%% Read until the connection process has handed all the data
		%% to the kernel. How much data the kernel buffers can hold
		%% depends on the system so we do not assume a size. The
		%% connection process then exits without waiting for the
		%% client to read the rest of the data.
		RecvUntilSent = fun RecvUntilSent(Acc) ->
			case do_is_send_queue_empty(ConnPid) of
				true ->
					Acc;
				false ->
					case raw_recv(Client, 0, 10000) of
						{ok, Bin} ->
							RecvUntilSent(<<Acc/binary, Bin/binary>>);
						%% The client may read everything before the process is seen in the loop.
						{error, closed} ->
							Acc
					end
			end
		end,
		Body0 = RecvUntilSent(Rest),
		receive {'DOWN', MRef, process, ConnPid, _} -> ok after 5000 -> error(timeout) end,
		Recv = fun Recv(Acc) ->
			case raw_recv(Client, 0, 1000) of
				{ok, Bin} -> Recv(<<Acc/binary, Bin/binary>>);
				{error, closed} -> Acc;
				%% The socket was already seen closed in RecvUntilSent.
				{error, enotconn} -> Acc
			end
		end,
		Body1 = Recv(<<>>),
		true = (byte_size(Body1) > 0) orelse (Body0 =:= <<0:32000000>>),
		%% The whole response body was received.
		true = <<Body0/binary, Body1/binary>> =:= <<0:32000000>>
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

linger_timeout_slow_client_deadline(Config) ->
	doc("The connection must be reset once send_timeout has elapsed after "
		"the linger timeout, even if the client keeps reading, when data "
		"is still queued for sending."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME,
			[{port, 0}, {sndbuf, 4096}, {high_watermark, 64000000}, {send_timeout, 1000}], #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => 100
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
		ok = raw_send(Client, "GET /resp/stream_body/large HTTP/1.0\r\nhost: localhost\r\n\r\n"),
		Data = raw_recv_head(Client),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{_, Rest} = cow_http:parse_headers(Rest0),
		%% Read 500000 bytes every 300ms, about 2.4s in total,
		%% until the connection gets reset.
		Recv = fun
			Recv(0) ->
				ok;
			Recv(Left) ->
				Len = min(Left, 500000),
				case raw_recv(Client, Len, 5000) of
					{ok, _} ->
						timer:sleep(300),
						Recv(Left - Len);
					{error, closed} ->
						{closed, Left}
				end
		end,
		Size = 4000000 - byte_size(Rest),
		{closed, Left} = Recv(Size),
		%% Data is sent until the deadline.
		true = Left =< Size - 1000000,
		%% The connection process exits around 100ms + 1000ms.
		receive {'DOWN', MRef, process, ConnPid, _} -> ok after 1000 -> error(timeout) end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

linger_timeout_slow_client_send_timeout_infinity(Config) ->
	doc("Data still queued for sending when the linger timeout expires "
		"must reach clients that read slowly when send_timeout is infinity."),
	%% The high watermark allows queueing the whole response without blocking.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME,
			[{port, 0}, {sndbuf, 4096}, {high_watermark, 64000000}, {send_timeout, infinity}], #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => 100
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
		ok = raw_send(Client, "GET /resp/stream_body/large HTTP/1.0\r\nhost: localhost\r\n\r\n"),
		%% Only start reading after the linger timeout has expired.
		timer:sleep(1000),
		Data = raw_recv_head(Client),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{_, Rest} = cow_http:parse_headers(Rest0),
		Bits = 32000000 - bit_size(Rest),
		raw_expect_recv(Client, <<0:Bits>>),
		{error, closed} = raw_recv(Client, 1, 1000)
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
	Client = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
	ok = raw_send(Client, "GET /resp/stream_body/large HTTP/1.0\r\nhost: localhost\r\n\r\n"),
	_ = raw_recv_head(Client),
	[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
	ok = do_wait_for_linger_loop(ConnPid),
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
		linger_timeout => 1500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	%% The slow client's response is still being sent when the listener is
	%% stopped. The slow client does not read.
	Slow = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
	ok = raw_send(Slow, "GET /resp/stream_body/large_delayed_fin HTTP/1.1\r\nhost: localhost\r\n\r\n"),
	_ = raw_recv_head(Slow),
	[SlowPid] = ranch:procs(?FUNCTION_NAME, connections),
	%% The fast client's response is queued and the connection
	%% process is in the linger loop when the listener is stopped.
	Fast = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
	ok = raw_send(Fast, "GET /resp/stream_body/large HTTP/1.0\r\nhost: localhost\r\n\r\n"),
	Data = raw_recv_head(Fast),
	[FastPid] = ranch:procs(?FUNCTION_NAME, connections) -- [SlowPid],
	ok = do_wait_for_linger_loop(FastPid),
	Self = self(),
	_ = spawn_link(fun() ->
		Self ! {stop_listener, timer:tc(cowboy, stop_listener, [?FUNCTION_NAME])}
	end),
	%% The fast client reads the whole response.
	{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
	{_, Rest} = cow_http:parse_headers(Rest0),
	Bits = 32000000 - bit_size(Rest),
	raw_expect_recv(Fast, <<0:Bits>>),
	{error, closed} = raw_recv(Fast, 1, 5000),
	%% The linger timeout still applies to the slow client's connection.
	ok = do_wait_for_linger_loop(SlowPid),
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
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME,
			[{port, 0}, {sndbuf, 4096}, {high_watermark, 64000000}, {send_timeout, 3000}], #{
		env => #{dispatch => init_dispatch(Config)},
		linger_timeout => 100
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
		ok = raw_send(Client, "GET /resp/stream_body/large HTTP/1.0\r\nhost: localhost\r\n\r\n"),
		timer:sleep(100),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		%% The linger timeout has expired and the client is not reading.
		timer:sleep(200),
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
		{error, closed} = raw_recv(Client, 4000000, 1000)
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
		Client = raw_open([{type, tcp}, {port, Port}|Config]),
		ok = raw_send(Client, "GET / HTTP/1.1\r\nhost: localhost\r\nconnection: close\r\n\r\n"),
		_ = raw_recv_head(Client),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		ok = do_wait_for_linger_loop(ConnPid),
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
		Client = raw_open([{type, tcp}, {port, Port}, {opts, [{recbuf, 4096}]}|Config]),
		ok = raw_send(Client, "GET /resp/stream_body/large_delayed_fin HTTP/1.1\r\nhost: localhost\r\n\r\n"),
		_ = raw_recv_head(Client),
		[ConnPid] = ranch:procs(?FUNCTION_NAME, connections),
		MRef = monitor(process, ConnPid),
		%% The response is still being sent and the client does not read.
		ok = sys:terminate(ConnPid, shutdown),
		ok = do_wait_for_linger_loop(ConnPid),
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

max_authority_length_host_header(Config) ->
	doc("Confirm the max_authority_length option correctly limits "
		"the length of the authority component in the host header."),
	Dispatch = cowboy_router:compile([{'_', [{"/", hello_h, []}]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		max_authority_length => 10
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		RawConfig = [{port, Port}, {type, tcp}, {opts, []}|Config],
		%% At limit.
		#{code := 200} = rfc7230_SUITE:do_raw(RawConfig,
			"GET / HTTP/1.1\r\n"
			"Host: example.co\r\n"
			"\r\n"),
		%% Over limit.
		#{code := 414, client := Client} = rfc7230_SUITE:do_raw(RawConfig,
			"GET / HTTP/1.1\r\n"
			"Host: example.com\r\n"
			"\r\n"),
		{error, closed} = raw_recv(Client, 0, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_authority_length_request_line(Config) ->
	doc("Confirm the max_authority_length option correctly limits "
		"the length of the authority component in the absolute-form "
		"target of the request line."),
	Dispatch = cowboy_router:compile([{'_', [{"/", hello_h, []}]}]),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => Dispatch},
		max_authority_length => 10
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		RawConfig = [{port, Port}, {type, tcp}, {opts, []}|Config],
		%% At limit.
		#{code := 200} = rfc7230_SUITE:do_raw(RawConfig,
			"GET http://example.co/ HTTP/1.1\r\n"
			"Host: example.co\r\n"
			"\r\n"),
		%% Over limit.
		#{code := 414, client := Client} = rfc7230_SUITE:do_raw(RawConfig,
			"GET http://example.com/ HTTP/1.1\r\n"
			"Host: example.com\r\n"
			"\r\n"),
		{error, closed} = raw_recv(Client, 0, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_authorization_header_value_length(Config) ->
	doc("Confirm the max_authorization_header_value_length option "
		"correctly limits the length of authorization header values."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		max_authorization_header_value_length => 2048
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		do_max_header_value_length(Config, Port,
			<<"authorization">>, 2048),
		%% Confirm that other headers still use the default limit.
		do_max_header_value_length(Config, Port,
			<<"my-header">>, 4096)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_cookie_header_value_length(Config) ->
	doc("Confirm the max_cookie_header_value_length option "
		"correctly limits the length of cookie header values."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		max_cookie_header_value_length => 2048
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		do_max_header_value_length(Config, Port,
			<<"cookie">>, 2048),
		%% Confirm that other headers still use the default limit.
		do_max_header_value_length(Config, Port,
			<<"my-header">>, 4096)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_header_value_length(Config) ->
	doc("Confirm the max_header_value_length option "
		"correctly limits the length of header values."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		max_header_value_length => 2048
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		do_max_header_value_length(Config, Port,
			<<"my-header">>, 2048)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

max_header_value_length_default(Config) ->
	doc("Confirm the max_header_value_length option "
		"correctly limits the length of header values."),
	do_max_header_value_length(Config, config(port, Config),
		<<"my-header">>, 4096).

do_max_header_value_length(Config, Port, Name, MaxLen) ->
	ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
	{ok, http} = gun:await_up(ConnPid),
	StreamRef1 = gun:get(ConnPid, "/", #{Name => lists:duplicate(MaxLen, $a)}),
	{response, nofin, 200, _} = gun:await(ConnPid, StreamRef1),
	%% We * 2 because this is a soft limit.
	StreamRef2 = gun:get(ConnPid, "/", #{Name => lists:duplicate(MaxLen * 2, $a)}),
	{response, fin, 431, _} = gun:await(ConnPid, StreamRef2),
	gun:close(ConnPid).

persistent_term_router(Config) ->
	doc("The router can retrieve the routes from persistent_term storage."),
	persistent_term:put(?FUNCTION_NAME, init_dispatch(Config)),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => {persistent_term, ?FUNCTION_NAME}}
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		StreamRef = gun:get(ConnPid, "/"),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

request_timeout(Config) ->
	doc("Ensure the request_timeout drops connections when requests "
		"fail to come in fast enough."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		{error, {down, {shutdown, closed}}} = gun:await(ConnPid, undefined, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

request_timeout_pipeline(Config) ->
	doc("Ensure the request_timeout drops connections when requests "
		"fail to come in fast enough after pipelined requests went through."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		StreamRef1 = gun:get(ConnPid, "/"),
		StreamRef2 = gun:get(ConnPid, "/"),
		StreamRef3 = gun:get(ConnPid, "/"),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef1),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef2),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef3),
		{error, {down, {shutdown, closed}}} = gun:await(ConnPid, undefined, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

request_timeout_pipeline_delay(Config) ->
	doc("Ensure the request_timeout does not trigger on requests "
		"coming in after a large request body."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		StreamRef1 = gun:post(ConnPid, "/", #{}, <<0:8000000>>),
		StreamRef2 = gun:get(ConnPid, "/delay_hello"),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef1),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef2),
		{error, {down, {shutdown, closed}}} = gun:await(ConnPid, undefined, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

request_timeout_skip_body(Config) ->
	doc("Ensure the request_timeout drops connections when requests "
		"fail to come in fast enough after skipping a request body."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, <<
			"POST / HTTP/1.1\r\n"
			"host: localhost\r\n"
			"content-length: 12\r\n\r\n"
		>>),
		Data = raw_recv_head(Client),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{Headers, Rest} = cow_http:parse_headers(Rest0),
		{_, Len} = lists:keyfind(<<"content-length">>, 1, Headers),
		<<"Hello world!">> = raw_recv_rest(Client, binary_to_integer(Len), Rest),
		%% We then send the request data that should be skipped by Cowboy.
		timer:sleep(100),
		raw_send(Client, <<"Hello world!">>),
		%% Connection should be closed by the request_timeout after that.
		{error, closed} = raw_recv(Client, 1, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

request_timeout_skip_body_more(Config) ->
	doc("Ensure the request_timeout drops connections when requests "
		"fail to come in fast enough after skipping a request body."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, <<
			"POST / HTTP/1.1\r\n"
			"host: localhost\r\n"
			"content-length: 12\r\n\r\n"
		>>),
		Data = raw_recv_head(Client),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{Headers, Rest} = cow_http:parse_headers(Rest0),
		{_, Len} = lists:keyfind(<<"content-length">>, 1, Headers),
		<<"Hello world!">> = raw_recv_rest(Client, binary_to_integer(Len), Rest),
		%% We then send the request data that should be skipped by Cowboy.
		timer:sleep(100),
		raw_send(Client, <<"Hello world!">>),
		%% Send the start of another request.
		ok = raw_send(Client, <<
			"GET / HTTP/1.1\r\n"
			"host: localhost\r\n"
			%% Missing final \r\n on purpose.
		>>),
		%% Connection should be closed by the request_timeout after that.
		%% We attempt to send a 408 response on a best effort basis so
		%% that is accepted as well.
		case raw_recv(Client, 13, 1000) of
			{error, closed} -> ok;
			{ok, <<"HTTP/1.1 408 ", _/bits>>} -> ok
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

request_timeout_infinity(Config) ->
	doc("Ensure the request_timeout option accepts the infinity value."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		request_timeout => infinity
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		timer:sleep(500),
		#{socket := Socket} = gun:info(ConnPid),
		Pid = get_remote_pid_tcp(Socket),
		Ref = erlang:monitor(process, Pid),
		receive
			{'DOWN', Ref, process, Pid, Reason} ->
				error(Reason)
		after 1000 ->
			gun:close(ConnPid)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

set_options_chunked_false(Config) ->
	doc("Confirm the option chunked can be dynamically set to disable "
		"chunked transfer-encoding. This results in the closing of the "
		"connection after the current request."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		chunked => true
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Request = "GET /set_options/chunked_false HTTP/1.1\r\nhost: localhost\r\n\r\n",
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client, Request),
		Data = raw_recv_head(Client),
		%% Cowboy always advertises itself as HTTP/1.1.
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{Headers, Rest} = cow_http:parse_headers(Rest0),
		false = lists:keyfind(<<"content-length">>, 1, Headers),
		false = lists:keyfind(<<"transfer-encoding">>, 1, Headers),
		Bits = 8000000 - bit_size(Rest),
		raw_expect_recv(Client, <<0:Bits>>),
		{error, closed} = raw_recv(Client, 1, 1000)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

set_options_chunked_false_ignored(Config) ->
	doc("Confirm the option chunked can be dynamically set to disable "
		"chunked transfer-encoding, and that it is ignored if the "
		"response is not streamed."),
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		chunked => true
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		%% We do a first request setting the option but not
		%% using chunked transfer-encoding in the response.
		StreamRef1 = gun:get(ConnPid, "/set_options/chunked_false_ignored"),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef1),
		{ok, <<"Hello world!">>} = gun:await_body(ConnPid, StreamRef1),
		%% We then do a second request to confirm that chunked
		%% is not disabled for that second request.
		StreamRef2 = gun:get(ConnPid, "/resp/stream_reply2/200"),
		{response, nofin, 200, Headers} = gun:await(ConnPid, StreamRef2),
		{_, <<"chunked">>} = lists:keyfind(<<"transfer-encoding">>, 1, Headers),
		gun:close(ConnPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

set_options_idle_timeout(Config) ->
	doc("Confirm that the idle_timeout option can be dynamically "
		"set to change how long Cowboy will wait before it closes the connection."),
	%% We start with a long timeout and then cut it short.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 60000
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		timer:sleep(500),
		#{socket := Socket} = gun:info(ConnPid),
		Pid = get_remote_pid_tcp(Socket),
		_ = gun:post(ConnPid, "/set_options/idle_timeout_short",
			[{<<"content-type">>, <<"text/plain">>}]),
		Ref = erlang:monitor(process, Pid),
		receive
			{'DOWN', Ref, process, Pid, _} ->
				ok
		after 2000 ->
			error(timeout)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

set_options_idle_timeout_only_applies_to_current_request(Config) ->
	doc("Confirm that changes to the idle_timeout option only apply to the current stream."),
	%% We start with a long timeout and then cut it short.
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], #{
		env => #{dispatch => init_dispatch(Config)},
		idle_timeout => 500
	}),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		ConnPid = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
		{ok, http} = gun:await_up(ConnPid),
		timer:sleep(500),
		#{socket := Socket} = gun:info(ConnPid),
		Pid = get_remote_pid_tcp(Socket),
		StreamRef = gun:post(ConnPid, "/set_options/idle_timeout_long",
			[{<<"content-type">>, <<"text/plain">>}]),
		Ref = erlang:monitor(process, Pid),
		receive
			{'DOWN', Ref, process, Pid, Reason} ->
				error(Reason)
		after 2000 ->
			ok
		end,
		%% Finish the first request and start a second one to confirm
		%% the idle_timeout option is back to normal.
		gun:data(ConnPid, StreamRef, fin, <<"Hello!">>),
		{response, nofin, 200, _} = gun:await(ConnPid, StreamRef),
		{ok, <<"Hello!">>} = gun:await_body(ConnPid, StreamRef),
		_ = gun:post(ConnPid, "/echo/read_body",
			[{<<"content-type">>, <<"text/plain">>}]),
		receive
			{'DOWN', Ref, process, Pid, _} ->
				ok
		after 2000 ->
			error(timeout)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

switch_protocol_flush(Config) ->
	doc("Confirm that switch_protocol does not flush unrelated messages."),
	ProtoOpts = #{
		env => #{dispatch => init_dispatch(Config)},
		stream_handlers => [switch_protocol_flush_h]
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Self = self(),
		ConnPid = gun_open([{port, Port}, {type, tcp}, {protocol, http}|Config]),
		_ = gun:get(ConnPid, "/", [
			{<<"x-test-pid">>, pid_to_list(Self)}
		]),
		receive
			{Self, Events} ->
				switch_protocol_flush_h:validate(Events)
		after 5000 ->
			error(timeout)
		end
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

graceful_shutdown_connection(Config) ->
	doc("Check that the current request is handled before gracefully "
	    "shutting down a connection."),
	Dispatch = cowboy_router:compile([{"localhost", [
		{"/hello", hello_h, #{}},
		{"/delay_hello", delay_hello_h,
			#{delay => 1000, notify_received => self()}}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch}
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, [{port, 0}], ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	try
		Client = raw_open([{type, tcp}, {port, Port}, {opts, []}|Config]),
		ok = raw_send(Client,
			"GET /delay_hello HTTP/1.1\r\n"
			"Host: localhost\r\n\r\n"
			"GET /hello HTTP/1.1\r\n"
			"Host: localhost\r\n\r\n"),
		receive {request_received, <<"/delay_hello">>} -> ok end,
		CowboyConnPid = get_remote_pid_tcp(element(2, Client)),
		CowboyConnRef = erlang:monitor(process, CowboyConnPid),
		ok = sys:terminate(CowboyConnPid, system_is_going_down),
		Data = raw_recv_head(Client),
		{'HTTP/1.1', 200, _, Rest0} = cow_http:parse_status_line(Data),
		{Headers, Rest} = cow_http:parse_headers(Rest0),
		<<"close">> = proplists:get_value(<<"connection">>, Headers),
		<<"Hello world!">> = raw_recv_rest(Client, byte_size(<<"Hello world!">>), Rest),
		{error, closed} = raw_recv(Client, 0, 1000),
		receive
			{'DOWN', CowboyConnRef, process, CowboyConnPid, _Reason} ->
				ok
		end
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
			#{delay => 0, notify_received => self(), wait_for_go => true}},
		{"/long_delay_hello", delay_hello_h,
			#{delay => 0, notify_received => self(), wait_for_go => true}}
	]}]),
	ProtoOpts = #{
		env => #{dispatch => Dispatch}
	},
	{ok, _} = cowboy:start_clear(?FUNCTION_NAME, TransOpts, ProtoOpts),
	Port = ranch:get_port(?FUNCTION_NAME),
	ConnPid1 = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
	Ref1 = gun:get(ConnPid1, "/delay_hello"),
	ConnPid2 = gun_open([{type, tcp}, {protocol, http}, {port, Port}|Config]),
	Ref2 = gun:get(ConnPid2, "/long_delay_hello"),
	Pid1 = receive {request_received, <<"/delay_hello">>, P1} -> P1 end,
	receive {request_received, <<"/long_delay_hello">>, _} -> ok end,
	%% stop_listener waits for the shutdown timeout of the long request.
	%% Run it in another process so we can unblock the short request
	%% after Ranch has delivered shutdown to the connection.
	CowboyConnPid = ct_helper:get_parent_pid(Pid1),
	Session = trace:session_create(?FUNCTION_NAME, self(), []),
	1 = trace:process(Session, CowboyConnPid, true, ['receive']),
	Self = self(),
	_ = spawn(fun() ->
		ok = cowboy:stop_listener(?FUNCTION_NAME),
		Self ! {listener_stopped, self()}
	end),
	try
		receive
			{trace, CowboyConnPid, 'receive', {'EXIT', _, shutdown}} ->
				ok
		after 2000 ->
			error({timeout, process_info(CowboyConnPid, messages)})
		end
	after
		trace:session_destroy(Session)
	end,
	Pid1 ! go,
	%% Check that the 1st request is handled before shutting down.
	{response, nofin, 200, RespHeaders} = gun:await(ConnPid1, Ref1),
	<<"close">> = proplists:get_value(<<"connection">>, RespHeaders),
	{ok, RespBody} = gun:await_body(ConnPid1, Ref1),
	<<"Hello world!">> = iolist_to_binary(RespBody),
	gun:close(ConnPid1),
	receive {listener_stopped, _} -> ok end,
	%% Check that the 2nd request is not handled.
	{error, {stream_error, closed}} = gun:await(ConnPid2, Ref2),
	gun:close(ConnPid2).

send_timeout_close(_Config) ->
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
		{ok, ClientSocket} = gen_tcp:connect("localhost", Port,
			[{recbuf, 10}, {buffer, 10}, {active, false}, {packet, 0}]),
		ok = gen_tcp:send(ClientSocket, [
			"GET /endless HTTP/1.1\r\n",
			"Host: localhost:", integer_to_list(Port), "\r\n",
			"x-test-pid: ", pid_to_list(self()), "\r\n\r\n"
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
		false = erlang:is_process_alive(ServerPid)
	after
		cowboy:stop_listener(?FUNCTION_NAME)
	end.

%% Wait for a connection process to enter the linger loop.
do_wait_for_linger_loop(Pid) ->
	do_wait_for_linger_loop(Pid, 500).

do_wait_for_linger_loop(_, 0) ->
	error(timeout);
do_wait_for_linger_loop(Pid, N) ->
	case process_info(Pid, current_function) of
		{current_function, {_, terminate_linger_loop, _}} ->
			ok;
		{current_function, _} ->
			timer:sleep(10),
			do_wait_for_linger_loop(Pid, N - 1)
	end.

%% Whether a connection process in the linger loop has handed all
%% the data queued for sending to the kernel. Only clear TCP
%% connections are supported: the TCP port is then owned by the
%% connection process. The socket backend has no such queue: the
%% process only enters the linger loop once the kernel has accepted
%% all the data. A process that already exited has nothing left
%% to hand to the kernel either.
do_is_send_queue_empty(Pid) ->
	case process_info(Pid, [current_function, links]) of
		[{current_function, {_, terminate_linger_loop, _}}, {links, Links}] ->
			%% Going through all the ports can take seconds under heavy load.
			lists:all(fun
				(Port) when is_port(Port) ->
					case erlang:port_info(Port, name) of
						{name, "tcp_inet"} ->
							inet:getstat(Port, [send_pend]) =:= {ok, [{send_pend, 0}]};
						_ ->
							true
					end;
				(_) ->
					true
			end, Links);
		[{current_function, _}, _] ->
			false;
		undefined ->
			true
	end.
