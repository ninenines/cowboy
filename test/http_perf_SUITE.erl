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

-module(http_perf_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [config/2]).
-import(ct_helper, [doc/1]).

%% Added cases stay short. Hello and upload cases keep 10000.
reqs() -> 200.
body_reqs() -> 32.

%% ct.

all() ->
	%% @todo Enable HTTP/3 for this test suite.
	cowboy_test:common_all() -- [{group, h3}, {group, h3_compress}].

groups() ->
	cowboy_test:common_groups(ct_helper:all(?MODULE), no_parallel).

init_per_suite(Config) ->
	do_log("", []),
	%% Optionally enable `perf` for the current node.
%	spawn(fun() -> ct:pal(os:cmd("perf record -g -F 9999 -o /tmp/http_perf.data -p " ++ os:getpid() ++ " -- sleep 60")) end),
	Priv = config(priv_dir, Config),
	SendFile = filename:join(Priv, "sendfile.bin"),
	Text64 = binary:copy(<<"abcdefghijklmnopqrstuvwxyz012345">>, 2048),
	Text8 = binary:part(Text64, 0, 8192),
	Rand8 = rand:bytes(8192),
	Gzip = zlib:gzip(rand:bytes(16384)),
	ok = file:write_file(SendFile, Text64),
	persistent_term:put({?MODULE, text64}, Text64),
	persistent_term:put({?MODULE, text8}, Text8),
	persistent_term:put({?MODULE, rand8}, Rand8),
	persistent_term:put({?MODULE, gzip}, Gzip),
	[{sendfile, SendFile}|Config].

end_per_suite(_) ->
	_ = [persistent_term:erase({?MODULE, Key})
		|| Key <- [text64, text8, rand8, gzip]],
	ok.

init_per_group(Name, Config) ->
	[{group, Name}|cowboy_test:init_common_groups(Name, Config, ?MODULE, #{
		%% HTTP/1.1
		max_keepalive => infinity,
		%% HTTP/2
		connection_window_margin_size => 64*1024,
		enable_connect_protocol => true,
		env => #{dispatch => init_dispatch(Config)},
		max_frame_size_sent => 64*1024,
		max_frame_size_received => 16384 * 1024 - 1,
		max_received_frame_rate => {10_000_000, 1},
		stream_window_data_threshold => 1024,
		stream_window_margin_size => 64*1024
	})].

end_per_group(Name, _) ->
	do_log("", []),
	cowboy_test:stop_group(Name).

%% Routes.

init_dispatch(Config) ->
	cowboy_router:compile([{'_', [
		{"/", hello_h, []},
		{"/read_body", read_body_h, []},
		{"/text64", http_perf_h, text64},
		{"/text8", http_perf_h, text8},
		{"/rand8", http_perf_h, rand8},
		{"/stream", http_perf_h, stream},
		{"/sendfile", cowboy_static, {file, config(sendfile, Config), [
			{etag, false},
			{mimetypes, {<<"application">>, <<"octet-stream">>, []}}
		]}},
		{"/rest", rest_hello_h, []},
		{"/users/:id", hello_h, []}
	]}]).

%% Tests: Hello world.

plain_h_hello_1(Config) ->
	doc("Plain HTTP handler Hello World; 10K requests per 1 client."),
	do_bench_get(?FUNCTION_NAME, "/", #{}, 1, 10000, Config).

plain_h_hello_10(Config) ->
	doc("Plain HTTP handler Hello World; 10K requests per 10 clients."),
	do_bench_get(?FUNCTION_NAME, "/", #{}, 10, 10000, Config).

stream_h_hello_1(Config) ->
	doc("Stream handler Hello World; 10K requests per 1 client."),
	do_stream_h_hello(?FUNCTION_NAME, Config, 1).

stream_h_hello_10(Config) ->
	doc("Stream handler Hello World; 10K requests per 10 clients."),
	do_stream_h_hello(?FUNCTION_NAME, Config, 10).

do_stream_h_hello(What, Config, NumClients) ->
	do_with_proto(Config, fun(ProtoOpts) ->
		StreamHandlers = case ProtoOpts of
			#{stream_handlers := _} -> [cowboy_compress_h, stream_hello_h];
			_ -> [stream_hello_h]
		end,
		ProtoOpts#{
			env => #{},
			stream_handlers => StreamHandlers
		}
	end, fun() ->
		do_bench_get(What, "/", #{}, NumClients, 10000, Config)
	end).

%% Tests: Request headers.

headers_cookie_1(Config) ->
	doc("GET with a 3000-byte cookie header."),
	do_bench_get(?FUNCTION_NAME, "/", cookie_headers(), 1, reqs(), Config).

headers_cookie_10(Config) ->
	doc("GET with a 3000-byte cookie header; 10 clients."),
	do_bench_get(?FUNCTION_NAME, "/", cookie_headers(), 10, reqs(), Config).

headers_many_1(Config) ->
	doc("GET with 40 small headers."),
	do_bench_get(?FUNCTION_NAME, "/", many_headers(), 1, reqs(), Config).

headers_many_10(Config) ->
	doc("GET with 40 small headers; 10 clients."),
	do_bench_get(?FUNCTION_NAME, "/", many_headers(), 10, reqs(), Config).

cookie_headers() ->
	#{<<"cookie">> => binary:copy(<<"a">>, 3000)}.

many_headers() ->
	lists:foldl(fun(I, Acc) ->
		Name = iolist_to_binary(io_lib:format("x-~2..0b", [I])),
		Acc#{Name => <<"v">>}
	end, #{}, lists:seq(1, 40)).

%% Tests: Response bodies.

resp_body_64k(Config) ->
	doc("Content-length response of 64KiB."),
	do_bench_get(?FUNCTION_NAME, "/text64", #{}, 1, body_reqs(), Config).

resp_stream_64k(Config) ->
	doc("Streamed response of 64KiB in 8KiB chunks."),
	do_bench_get(?FUNCTION_NAME, "/stream", #{}, 1, body_reqs(), Config).

resp_sendfile_64k(Config) ->
	doc("cowboy_static sendfile of a 64KiB file."),
	do_bench_get(?FUNCTION_NAME, "/sendfile", #{}, 1, body_reqs(), Config).

%% Tests: Compression.

compress_text_8k(Config) ->
	doc("8KiB compressible response. Deflated when cowboy_compress_h is installed."),
	do_bench_get(?FUNCTION_NAME, "/text8", #{}, 1, body_reqs(), Config).

compress_rand_8k(Config) ->
	doc("8KiB incompressible response. Deflated when cowboy_compress_h is installed."),
	do_bench_get(?FUNCTION_NAME, "/rand8", #{}, 1, body_reqs(), Config).

decompress_gzip(Config) ->
	doc("Gzip request body through cowboy_decompress_h."),
	Body = persistent_term:get({?MODULE, gzip}),
	do_with_proto(Config, fun(ProtoOpts) ->
		SH = maps:get(stream_handlers, ProtoOpts, [cowboy_stream_h]),
		ProtoOpts#{stream_handlers => [cowboy_decompress_h|SH]}
	end, fun() ->
		do_bench_post(?FUNCTION_NAME, "/read_body",
			#{<<"content-encoding">> => <<"gzip">>}, Body, 1, body_reqs(), Config)
	end).

%% Tests: Upload.

plain_h_1M_post_1(Config) ->
	doc("Plain HTTP handler body reading; 10K requests per 1 client."),
	do_bench_post(?FUNCTION_NAME, "/read_body", #{}, <<0:8_000_000>>, 1, 10000, Config).

plain_h_1M_post_10(Config) ->
	doc("Plain HTTP handler body reading; 10K requests per 10 clients."),
	do_bench_post(?FUNCTION_NAME, "/read_body", #{}, <<0:8_000_000>>, 10, 10000, Config).

plain_h_10G_post(Config) ->
	doc("Plain HTTP handler body reading; 1 request with a 10GB body."),
	do_bench_post_one_large(?FUNCTION_NAME, "/read_body", #{}, 10_000, <<0:8_000_000>>, Config).

%% Tests: HTTP/1.1 shapes that the keepalive GET loop does not hit.

h1_pipeline(Config) ->
	doc("Pipeline 8 small HTTP/1.1 GETs in one write."),
	case config(protocol, Config) of
		http2 -> {skip, "Pipelining is HTTP/1.1."};
		http -> do_h1_pipeline(Config)
	end.

h1_chunked_upload(Config) ->
	doc("Chunked HTTP/1.1 upload."),
	case config(protocol, Config) of
		http2 -> {skip, "Chunked upload is HTTP/1.1."};
		http -> do_h1_chunked(Config)
	end.

h1_expect_100(Config) ->
	doc("HTTP/1.1 upload with Expect: 100-continue."),
	case config(protocol, Config) of
		http2 -> {skip, "100-continue is HTTP/1.1."};
		http -> do_h1_expect(Config)
	end.

do_h1_pipeline(Config) ->
	{raw_client, Socket, Transport} = cowboy_test:raw_open(Config),
	Req = <<"GET / HTTP/1.1\r\nhost: localhost\r\n\r\n">>,
	PerWrite = 8,
	Rounds = 30,
	Blob = binary:copy(Req, PerWrite),
	try
		{Time, _} = timer:tc(fun() ->
			do_h1_pipeline_loop(Transport, Socket, Blob, Rounds, PerWrite)
		end),
		do_log_reqs(Config, h1_pipeline, Time, Rounds * PerWrite)
	after
		Transport:close(Socket)
	end.

do_h1_pipeline_loop(_, _, _, 0, _) ->
	ok;
do_h1_pipeline_loop(Transport, Socket, Blob, Rounds, PerWrite) ->
	ok = Transport:send(Socket, Blob),
	do_recv_hellos(Transport, Socket, PerWrite, <<>>),
	do_h1_pipeline_loop(Transport, Socket, Blob, Rounds - 1, PerWrite).

do_recv_hellos(_, _, 0, _) ->
	ok;
do_recv_hellos(Transport, Socket, N, Buf) ->
	case binary:match(Buf, <<"Hello world!">>) of
		nomatch ->
			{ok, Data} = Transport:recv(Socket, 0, 5000),
			do_recv_hellos(Transport, Socket, N, <<Buf/binary, Data/binary>>);
		{Pos, Len} ->
			Rest = binary:part(Buf, Pos + Len, byte_size(Buf) - Pos - Len),
			do_recv_hellos(Transport, Socket, N - 1, Rest)
	end.

do_h1_chunked(Config) ->
	Conn = do_gun_open(Config),
	Chunk = binary:copy(<<$c>>, 4096),
	N = body_reqs(),
	try
		{Time, _} = timer:tc(fun() -> do_h1_chunked_loop(Conn, Chunk, N) end),
		do_log_bytes(Config, h1_chunked_upload, Time, N * 2 * byte_size(Chunk))
	after
		gun:close(Conn)
	end.

do_h1_chunked_loop(_, _, 0) ->
	ok;
do_h1_chunked_loop(Conn, Chunk, N) ->
	Ref = gun:headers(Conn, <<"POST">>, "/read_body", #{
		<<"accept-encoding">> => <<"gzip">>
	}),
	gun:data(Conn, Ref, nofin, Chunk),
	gun:data(Conn, Ref, fin, Chunk),
	do_await_200(Conn, Ref),
	do_h1_chunked_loop(Conn, Chunk, N - 1).

do_h1_expect(Config) ->
	Conn = do_gun_open(Config),
	Body = binary:copy(<<$e>>, 4096),
	N = body_reqs(),
	try
		{Time, _} = timer:tc(fun() -> do_h1_expect_loop(Conn, Body, N) end),
		do_log_bytes(Config, h1_expect_100, Time, N * byte_size(Body))
	after
		gun:close(Conn)
	end.

do_h1_expect_loop(_, _, 0) ->
	ok;
do_h1_expect_loop(Conn, Body, N) ->
	Ref = gun:post(Conn, "/read_body", [
		{<<"accept-encoding">>, <<"gzip">>},
		{<<"expect">>, <<"100-continue">>},
		{<<"content-length">>, integer_to_binary(byte_size(Body))}
	]),
	{inform, 100, _} = gun:await(Conn, Ref, infinity),
	gun:data(Conn, Ref, fin, Body),
	do_await_200(Conn, Ref),
	do_h1_expect_loop(Conn, Body, N - 1).

%% Tests: HTTP/2 concurrency, HPACK, and frame size.

h2_concurrent(Config) ->
	doc("8 HTTP/2 streams in flight on one connection."),
	do_h2_only(Config, fun() -> do_h2_concurrent(Config) end).

h2_hpack_varied(Config) ->
	doc("HTTP/2 requests whose header values do not repeat."),
	do_h2_only(Config, fun() -> do_h2_hpack_varied(Config) end).

h2_continuation(Config) ->
	doc("HTTP/2 HEADERS split into CONTINUATION frames."),
	do_h2_only(Config, fun() -> do_h2_continuation(Config) end).

h2_data_frames_16k(Config) ->
	doc("HTTP/2 upload sent as 16KB DATA frames."),
	do_h2_only(Config, fun() -> do_h2_data_frames(Config) end).

do_h2_only(Config, Fun) ->
	case config(protocol, Config) of
		http -> {skip, "This case is HTTP/2."};
		http2 -> Fun()
	end.

do_h2_concurrent(Config) ->
	Conn = do_gun_open(Config),
	Streams = 8,
	Rounds = 15,
	try
		{Time, _} = timer:tc(fun() ->
			do_h2_concurrent_loop(Conn, Rounds, Streams)
		end),
		do_log_reqs(Config, h2_concurrent, Time, Rounds * Streams)
	after
		gun:close(Conn)
	end.

do_h2_concurrent_loop(_, 0, _) ->
	ok;
do_h2_concurrent_loop(Conn, Rounds, Streams) ->
	Refs = [gun:get(Conn, "/", #{<<"accept-encoding">> => <<"gzip">>})
		|| _ <- lists:seq(1, Streams)],
	_ = [do_await_200(Conn, Ref) || Ref <- Refs],
	do_h2_concurrent_loop(Conn, Rounds - 1, Streams).

do_h2_hpack_varied(Config) ->
	Conn = do_gun_open(Config),
	N = reqs(),
	try
		{Time, _} = timer:tc(fun() -> do_h2_hpack_loop(Conn, N) end),
		do_log_reqs(Config, h2_hpack_varied, Time, N)
	after
		gun:close(Conn)
	end.

do_h2_hpack_loop(_, 0) ->
	ok;
do_h2_hpack_loop(Conn, N) ->
	Id = integer_to_binary(N),
	Ref = gun:get(Conn, "/", #{
		<<"accept-encoding">> => <<"gzip">>,
		<<"x-request-id">> => Id,
		<<"x-trace">> => <<Id/binary, $-, Id/binary, $-, Id/binary,
			$-, Id/binary, $-, Id/binary>>
	}),
	do_await_200(Conn, Ref),
	do_h2_hpack_loop(Conn, N - 1).

do_h2_continuation(Config) ->
	%% Gun sends a header block in one HEADERS frame. Build CONTINUATION
	%% frames directly so the server's reassembly path is what gets timed.
	%% The value stays under the default 32KB header-list limit.
	Value = iolist_to_binary([16#21 + (I rem 94) || I <- lists:seq(1, 20000)]),
	Scheme = case config(type, Config) of
		ssl -> <<"https">>;
		tcp -> <<"http">>
	end,
	{Block, _} = cow_hpack:encode([
		{<<":method">>, <<"GET">>},
		{<<":scheme">>, Scheme},
		{<<":authority">>, <<"localhost">>},
		{<<":path">>, <<"/">>},
		{<<"accept-encoding">>, <<"gzip">>},
		{<<"x-big">>, Value}
	]),
	Bin = iolist_to_binary(Block),
	true = byte_size(Bin) > 8192,
	Frames = do_h2_cont_frames(Bin),
	{raw_client, Socket, Transport} = do_h2_handshake(Config),
	N = body_reqs(),
	try
		{Time, _} = timer:tc(fun() ->
			do_h2_continuation_loop(Transport, Socket, Frames, 1, N)
		end),
		do_log_reqs(Config, h2_continuation, Time, N)
	after
		Transport:close(Socket)
	end.

do_h2_handshake(Config) ->
	%% TLS HTTP/2 is selected with ALPN. Without it the server speaks HTTP/1.1.
	Config1 = case config(type, Config) of
		tcp ->
			Config;
		ssl ->
			Opts = config(opts, Config),
			lists:keystore(opts, 1, Config, {opts, [
				{alpn_advertised_protocols, [<<"h2">>]}
			|Opts]})
	end,
	{raw_client, Socket, Transport} = cowboy_test:raw_open(Config1),
	ok = Transport:send(Socket, [
		<<"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n">>,
		cow_http2:settings(#{})
	]),
	ok = do_h2_preface(Transport, Socket, false, false),
	{raw_client, Socket, Transport}.

%% Skip WINDOW_UPDATE and the other preface frames. Ack the server SETTINGS.
do_h2_preface(_, _, true, true) ->
	ok;
do_h2_preface(Transport, Socket, SawSettings, SawAck) ->
	{ok, <<Len:24>>} = Transport:recv(Socket, 3, 5000),
	{ok, <<Type:8, Flags:8, _:32, _Payload:Len/binary>>}
		= Transport:recv(Socket, 6 + Len, 5000),
	case Type of
		4 when Flags band 1 =:= 0 ->
			ok = Transport:send(Socket, cow_http2:settings_ack()),
			do_h2_preface(Transport, Socket, true, SawAck);
		4 when Flags band 1 =:= 1 ->
			do_h2_preface(Transport, Socket, SawSettings, true);
		_ ->
			do_h2_preface(Transport, Socket, SawSettings, SawAck)
	end.

do_h2_continuation_loop(_, _, _, _, 0) ->
	ok;
do_h2_continuation_loop(Transport, Socket, Frames, StreamID, N) ->
	ok = Transport:send(Socket, do_h2_cont_stamp(Frames, StreamID)),
	do_recv_hellos(Transport, Socket, 1, <<>>),
	do_h2_continuation_loop(Transport, Socket, Frames, StreamID + 2, N - 1).

%% Split the block into an 8KB HEADERS frame plus CONTINUATION frames.
do_h2_cont_frames(Block) ->
	do_h2_cont_frames(Block, true).

do_h2_cont_frames(Block, First) ->
	case byte_size(Block) > 8192 of
		true ->
			<<Part:8192/binary, Rest/binary>> = Block,
			[do_h2_cont_frame(First, false, Part)|do_h2_cont_frames(Rest, false)];
		false ->
			[do_h2_cont_frame(First, true, Block)]
	end.

do_h2_cont_frame(true, EndHeaders, Part) ->
	Len = byte_size(Part),
	EH = case EndHeaders of true -> 1; false -> 0 end,
	%% END_STREAM is set. END_HEADERS only on the last frame.
	{<<Len:24, 1:8, 0:5, EH:1, 0:1, 1:1>>, Part};
do_h2_cont_frame(false, EndHeaders, Part) ->
	Len = byte_size(Part),
	EH = case EndHeaders of true -> 1; false -> 0 end,
	{<<Len:24, 9:8, 0:5, EH:1, 0:2>>, Part}.

do_h2_cont_stamp(Frames, StreamID) ->
	[<<Hdr/binary, 0:1, StreamID:31, Part/binary>> || {Hdr, Part} <- Frames].

do_h2_data_frames(Config) ->
	Body = binary:copy(<<$d>>, 65536),
	Conn = do_gun_open(Config, #{http2_opts => #{max_frame_size_sent => 16384}}),
	N = body_reqs(),
	try
		{Time, _} = timer:tc(fun() -> do_h2_data_loop(Conn, Body, N) end),
		do_log_bytes(Config, h2_data_frames_16k, Time, N * byte_size(Body))
	after
		gun:close(Conn)
	end.

do_h2_data_loop(_, _, 0) ->
	ok;
do_h2_data_loop(Conn, Body, N) ->
	Ref = gun:post(Conn, "/read_body",
		#{<<"accept-encoding">> => <<"gzip">>}, Body),
	do_await_200(Conn, Ref),
	do_h2_data_loop(Conn, Body, N - 1).

%% Tests: Handler and router stacks.

rest_hello(Config) ->
	doc("REST hello world."),
	do_bench_get(?FUNCTION_NAME, "/rest", #{}, 1, reqs(), Config).

route_binding(Config) ->
	doc("Route with a path binding."),
	do_bench_get(?FUNCTION_NAME, "/users/42", #{}, 1, reqs(), Config).

route_many(Config) ->
	doc("Match the last route of a 400-entry dispatch."),
	Routes = [{'_', [
		{"/r/" ++ integer_to_list(I), hello_h, []}
		|| I <- lists:seq(1, 400)
	]}],
	Dispatch = cowboy_router:compile(Routes),
	do_with_proto(Config, fun(ProtoOpts) ->
		ProtoOpts#{env => #{dispatch => Dispatch}}
	end, fun() ->
		do_bench_get(route_many, "/r/400", #{}, 1, reqs(), Config)
	end).

metrics_hello(Config) ->
	doc("Hello world through cowboy_metrics_h."),
	do_with_proto(Config, fun(ProtoOpts) ->
		SH = maps:get(stream_handlers, ProtoOpts, [cowboy_stream_h]),
		ProtoOpts#{
			stream_handlers => [cowboy_metrics_h|SH],
			metrics_callback => fun(_) -> ok end
		}
	end, fun() ->
		do_bench_get(metrics_hello, "/", #{}, 1, reqs(), Config)
	end).

dynamic_buffer(Config) ->
	doc("Hello world with the dynamic buffer enabled and disabled."),
	do_dynamic_buffer(Config, {512, 131072}, dynamic_buffer_on),
	do_dynamic_buffer(Config, false, dynamic_buffer_off).

do_dynamic_buffer(Config, Dyn, What) ->
	Ref = {http_perf_dyn, What},
	Proto = #{
		env => #{dispatch => cowboy_router:compile([{'_', [
			{"/", hello_h, []}
		]}])},
		dynamic_buffer => Dyn
	},
	{ok, _} = do_start_listener(Config, Ref, Proto),
	Port = ranch:get_port(Ref),
	Config1 = [{port, Port}|Config],
	try
		do_bench_get(What, "/", #{}, 1, reqs(), Config1)
	after
		cowboy:stop_listener(Ref)
	end.

do_start_listener(Config, Ref, Proto) ->
	case config(type, Config) of
		tcp ->
			cowboy:start_clear(Ref, [{port, 0}], Proto);
		ssl ->
			cowboy:start_tls(Ref,
				config(opts, Config) ++ [{port, 0}, {verify, verify_none}],
				Proto)
	end.

%% Internal.

do_with_proto(Config, Update, Fun) ->
	Ref = config(ref, Config),
	ProtoOpts = ranch:get_protocol_options(Ref),
	ok = ranch:set_protocol_options(Ref, Update(ProtoOpts)),
	try
		Fun()
	after
		ok = ranch:set_protocol_options(Ref, ProtoOpts)
	end.

do_bench_get(What, Path, Headers, NumClients, NumRuns, Config) ->
	Clients = [spawn_link(?MODULE, do_bench_get_proc,
		[self(), What, Path, Headers, NumRuns, Config])
		|| _ <- lists:seq(1, NumClients)],
	{Time, _} = timer:tc(?MODULE, do_bench_wait, [What, Clients]),
	do_log_reqs(Config, What, Time, NumClients * NumRuns).

do_bench_get_proc(Parent, What, Path, Headers0, NumRuns, Config) ->
	ConnPid = do_gun_open(Config),
	Headers = Headers0#{<<"accept-encoding">> => <<"gzip">>},
	Parent ! {What, ready},
	receive {What, go} -> ok end,
	do_bench_get_run(ConnPid, Path, Headers, NumRuns),
	Parent ! {What, done},
	gun:close(ConnPid).

do_bench_get_run(_, _, _, 0) ->
	ok;
do_bench_get_run(ConnPid, Path, Headers, Num) ->
	Ref = gun:request(ConnPid, <<"GET">>, Path, Headers, <<>>),
	do_await_200(ConnPid, Ref),
	do_bench_get_run(ConnPid, Path, Headers, Num - 1).

do_bench_post(What, Path, Headers, Body, NumClients, NumRuns, Config) ->
	Clients = [spawn_link(?MODULE, do_bench_post_proc,
		[self(), What, Path, Headers, Body, NumRuns, Config])
		|| _ <- lists:seq(1, NumClients)],
	{Time, _} = timer:tc(?MODULE, do_bench_wait, [What, Clients]),
	do_log_reqs(Config, What, Time, NumClients * NumRuns).

do_bench_post_proc(Parent, What, Path, Headers0, Body, NumRuns, Config) ->
	ConnPid = do_gun_open(Config),
	Headers = Headers0#{<<"accept-encoding">> => <<"gzip">>},
	Parent ! {What, ready},
	receive {What, go} -> ok end,
	do_bench_post_run(ConnPid, Path, Headers, Body, NumRuns),
	Parent ! {What, done},
	gun:close(ConnPid).

do_bench_post_run(_, _, _, _, 0) ->
	ok;
do_bench_post_run(ConnPid, Path, Headers, Body, Num) ->
	Ref = gun:request(ConnPid, <<"POST">>, Path, Headers, Body),
	do_await_200(ConnPid, Ref),
	do_bench_post_run(ConnPid, Path, Headers, Body, Num - 1).

do_bench_post_one_large(What, Path, Headers, NumChunks, BodyChunk, Config) ->
	Client = spawn_link(?MODULE, do_bench_post_one_large_proc,
		[self(), What, Path, Headers, NumChunks, BodyChunk, Config]),
	{Time, _} = timer:tc(?MODULE, do_bench_wait, [What, [Client]]),
	do_log_reqs(Config, What, Time, 1).

do_bench_post_one_large_proc(Parent, What, Path, Headers0, NumChunks, BodyChunk, Config) ->
	ConnPid = do_gun_open(Config),
	Headers = Headers0#{<<"accept-encoding">> => <<"gzip">>},
	Parent ! {What, ready},
	receive {What, go} -> ok end,
	StreamRef = gun:headers(ConnPid, <<"POST">>, Path, Headers#{
		<<"content-length">> => integer_to_binary(NumChunks * byte_size(BodyChunk))
	}),
	do_bench_post_one_large_run(ConnPid, StreamRef, NumChunks - 1, BodyChunk),
	do_await_200(ConnPid, StreamRef),
	Parent ! {What, done},
	gun:close(ConnPid).

do_bench_post_one_large_run(ConnPid, StreamRef, 0, BodyChunk) ->
	gun:data(ConnPid, StreamRef, fin, BodyChunk);
do_bench_post_one_large_run(ConnPid, StreamRef, NumChunks, BodyChunk) ->
	gun:data(ConnPid, StreamRef, nofin, BodyChunk),
	do_bench_post_one_large_run(ConnPid, StreamRef, NumChunks - 1, BodyChunk).

do_bench_wait(What, Clients) ->
	_ = [receive {What, ready} -> ok end || _ <- Clients],
	_ = [ClientPid ! {What, go} || ClientPid <- Clients],
	_ = [receive {What, done} -> ok end || _ <- Clients],
	ok.

do_await_200(Conn, Ref) ->
	{response, IsFin, 200, _} = gun:await(Conn, Ref, infinity),
	{ok, _} = case IsFin of
		nofin -> gun:await_body(Conn, Ref, infinity);
		fin -> {ok, <<>>}
	end,
	ok.

do_gun_open(Config) ->
	do_gun_open(Config, #{}).

do_gun_open(Config, Extra) ->
	H2 = maps:merge(#{
		connection_window_margin_size => 64 * 1024,
		max_frame_size_received => 16384 * 1024 - 1,
		max_frame_size_sent => 64 * 1024,
		stream_window_data_threshold => 1024,
		stream_window_margin_size => 64 * 1024
	}, maps:get(http2_opts, Extra, #{})),
	TcpOpts = [{nodelay, true}|maps:get(tcp_opts, Extra, [])],
	cowboy_test:gun_open(Config, Extra#{
		http2_opts => H2,
		tcp_opts => TcpOpts
	}).

do_log_reqs(Config, What, Time, Reqs) ->
	do_log("~32s: ~8bµs ~8.1freqs/s", [
		do_label(Config, What), Time, Reqs / Time * 1_000_000]).

do_log_bytes(Config, What, Time, Bytes) ->
	do_log("~32s: ~8bµs ~8.1fMB/s", [
		do_label(Config, What), Time, Bytes / Time]).

do_label(Config, What) ->
	[atom_to_list(config(group, Config)), $., atom_to_list(What)].

do_log(Str, Args) ->
	ct:log(Str, Args),
	io:format(ct_default_gl, Str ++ "~n", Args).
