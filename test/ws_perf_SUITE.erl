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

-module(ws_perf_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [config/2]).
-import(ct_helper, [doc/1]).
-import(cowboy_test, [gun_open/2]).
-import(cowboy_test, [gun_down/1]).

%% ct.

all() ->
	[{group, binary}, {group, ascii}, {group, mixed}, {group, japanese},
		{group, frag}, {group, tls}].

groups() ->
	All = ct_helper:all(?MODULE),
	Frag = [F || F <- All, lists:prefix("echo_frag_", atom_to_list(F))],
	CommonGroups = cowboy_test:common_groups(All -- Frag, no_parallel),
	SubGroups = [G || G = {GN, _, _} <- CommonGroups,
		GN =:= http orelse GN =:= h2c orelse GN =:= http_compress orelse GN =:= h2c_compress],
	TlsTests = [echo_N_00256B, send_N_00256B],
	[
		{binary, [], SubGroups},
		{ascii, [], SubGroups},
		{mixed, [], SubGroups},
		{japanese, [], SubGroups},
		{frag, [], Frag},
		{tls, [], [
			{tls_https, [], TlsTests},
			{tls_h2, [], TlsTests}
		]}
	].

init_per_suite(Config) ->
	%% Optionally enable `perf` for the current node.
%	spawn(fun() -> ct:pal(os:cmd("perf record -g -F 9999 -o /tmp/ws_perf.data -p " ++ os:getpid() ++ " -- sleep 60")) end),
	Config.

end_per_suite(_Config) ->
	ok.

init_per_group(Name, Config) when Name =:= http; Name =:= http_compress ->
	init_info(Name, Config),
	cowboy_test:init_common_groups(Name, Config, ?MODULE);
init_per_group(Name, Config) when Name =:= h2c; Name =:= h2c_compress ->
	init_info(Name, Config),
	{Flavor, Opts} = case Name of
		h2c -> {vanilla, #{}};
		h2c_compress -> {compress, #{stream_handlers => [cowboy_compress_h, cowboy_stream_h]}}
	end,
	Config1 = cowboy_test:init_http(Name, Opts#{
		%% The margin sizes must be larger than the larger test message for plain sockets.
		connection_window_margin_size => 128*1024,
		enable_connect_protocol => true,
		env => #{dispatch => init_dispatch(Config)},
		max_frame_size_sent => 64*1024,
		max_frame_size_received => 16384 * 1024 - 1,
		max_received_frame_rate => {10_000_000, 1},
		stream_window_data_threshold => 1024,
		stream_window_margin_size => 128*1024
	}, [{flavor, Flavor}|Config]),
	lists:keyreplace(protocol, 1, Config1, {protocol, http2});
init_per_group(ascii, Config) ->
	init_text_data("ascii.txt", Config);
init_per_group(mixed, Config) ->
	init_text_data("grok_segond.txt", Config);
init_per_group(japanese, Config) ->
	init_text_data("japanese.txt", Config);
init_per_group(binary, Config) ->
	[{frame_type, binary}|Config];
init_per_group(frag, Config) ->
	Config1 = init_text_data("ascii.txt", Config),
	ct:pal("Fragmented Websocket frames (ascii.txt and binary)"),
	cowboy_test:init_http(frag, #{
		env => #{dispatch => init_dispatch(Config1)}
	}, Config1);
init_per_group(tls, Config) ->
	[{frame_type, binary}|Config];
init_per_group(Name, Config) when Name =:= tls_https; Name =:= tls_h2 ->
	ct:pal("Websocket over TLS (~s)", [Name]),
	Opts0 = #{
		env => #{dispatch => init_dispatch(Config)},
		max_frame_size_received => 16384 * 1024 - 1,
		max_received_frame_rate => {10_000_000, 1}
	},
	Opts = case Name of
		tls_https -> Opts0;
		tls_h2 -> Opts0#{
			connection_window_margin_size => 128*1024,
			enable_connect_protocol => true,
			max_frame_size_sent => 64*1024,
			stream_window_data_threshold => 1024,
			stream_window_margin_size => 128*1024
		}
	end,
	case Name of
		tls_https ->
			cowboy_test:init_https(Name, Opts, [{flavor, vanilla}|Config]);
		tls_h2 ->
			cowboy_test:init_http2(Name, Opts, [{flavor, vanilla}|Config])
	end.

init_info(Name, Config) ->
	DataInfo = case config(frame_type, Config) of
		text -> config(text_data_filename, Config);
		binary -> binary
	end,
	ConnInfo = case Name of
		http -> "cleartext HTTP/1.1";
		http_compress -> "cleartext HTTP/1.1 with compression";
		h2c -> "cleartext HTTP/2";
		h2c_compress -> "cleartext HTTP/2 with compression"
	end,
	ct:pal("Websocket over ~s (~s)", [ConnInfo, DataInfo]).

init_text_data(Filename, Config) ->
	{ok, Text} = file:read_file(filename:join(config(data_dir, Config), Filename)),
	[
		{frame_type, text},
		{text_data, Text},
		{text_data_filename, Filename}
	|Config].

end_per_group(Name, _Config) ->
	cowboy_test:stop_group(Name).

%% Dispatch configuration.

init_dispatch(_Config) ->
	%% Single frames go up to 16384KiB - 1, plus deflate expansion.
	WsOpts = #{max_frame_size => 16 * 1024 * 1024 + 64 * 1024},
	cowboy_router:compile([
		{"localhost", [
			{"/ws_echo", ws_echo, WsOpts},
			{"/ws_ignore", ws_ignore, WsOpts},
			{"/ws_flood", ws_flood, WsOpts}
		]}
	]).

%% Support functions for testing using Gun.

do_gun_open_ws(Path, Config) ->
	ConnPid = gun_open(Config, #{
		http2_opts => #{
			connection_window_margin_size => 64*1024,
			max_frame_size_sent => 64*1024,
			max_frame_size_received => 16384 * 1024 - 1,
			notify_settings_changed => true,
			stream_window_data_threshold => 1024,
			stream_window_margin_size => 64*1024
		},
		tcp_opts => [{nodelay, true}],
		ws_opts => #{
			compress => config(flavor, Config) =:= compress,
			%% Gun defaults to 1000000. Frames here go up to 16384KiB - 1.
			max_frame_size => 16 * 1024 * 1024 + 64 * 1024
		}
	}),
	case config(protocol, Config) of
		http -> ok;
		http2 ->
			{notify, settings_changed, #{enable_connect_protocol := true}}
				= gun:await(ConnPid, undefined) %% @todo Maybe have a gun:await/1?
	end,
	StreamRef = gun:ws_upgrade(ConnPid, Path),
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

receive_ws(ConnPid, StreamRef) ->
	receive
		{gun_ws, ConnPid, StreamRef, Frame} ->
			{ok, Frame}
	after 30000 ->
		{error, timeout}
	end.

%% Tests.

echo_1_00064KiB(Config) ->
	doc("Send and receive a 64KiB frame."),
	do_echo(Config, echo_1, 1, 64 * 1024).

echo_1_00256KiB(Config) ->
	doc("Send and receive a 256KiB frame."),
	do_echo(Config, echo_1, 1, 256 * 1024).

echo_1_01024KiB(Config) ->
	doc("Send and receive a 1024KiB frame."),
	do_echo(Config, echo_1, 1, 1024 * 1024).

echo_1_04096KiB(Config) ->
	doc("Send and receive a 4096KiB frame."),
	do_echo(Config, echo_1, 1, 4096 * 1024).

%% Minus one because frames can only get so big.
echo_1_16384KiB(Config) ->
	doc("Send and receive a 16384KiB - 1 frame."),
	do_echo(Config, echo_1, 1, 16384 * 1024 - 1).

echo_N_00000B(Config) ->
	doc("Send and receive a 0B frame 1000 times."),
	do_echo(Config, echo_N, 1000, 0).

echo_N_00256B(Config) ->
	doc("Send and receive a 256B frame 1000 times."),
	do_echo(Config, echo_N, 1000, 256).

echo_N_01024B(Config) ->
	doc("Send and receive a 1024B frame 1000 times."),
	do_echo(Config, echo_N, 1000, 1024).

echo_N_04096B(Config) ->
	doc("Send and receive a 4096B frame 1000 times."),
	do_echo(Config, echo_N, 1000, 4096).

echo_N_16384B(Config) ->
	doc("Send and receive a 16384B frame 1000 times."),
	do_echo(Config, echo_N, 1000, 16384).

%echo_N_16384B_10K(Config) ->
%	doc("Send and receive a 16384B frame 10000 times."),
%	do_echo(Config, echo_N, 10000, 16384).

do_echo(Config, What, Num, FrameSize) ->
	{ok, ConnPid, StreamRef} = do_gun_open_ws("/ws_echo", Config),
	FrameType = config(frame_type, Config),
	FrameData = case FrameType of
		text -> do_text_data(Config, FrameSize);
		binary -> rand:bytes(FrameSize)
	end,
	%% One frame so the processes are warm before the timed run.
	do_echo_loop(ConnPid, StreamRef, 1, FrameType, FrameData),
	{Time, _} = timer:tc(?MODULE, do_echo_loop, [ConnPid, StreamRef, Num, FrameType, FrameData]),
	do_log("~-6s ~-6s ~6s: ~8bµs", [What, FrameType, do_format_size(FrameSize), Time]),
	gun:ws_send(ConnPid, StreamRef, close),
	{ok, close} = receive_ws(ConnPid, StreamRef),
	gun_down(ConnPid).

do_echo_loop(_, _, 0, _, _) ->
	ok;
do_echo_loop(ConnPid, StreamRef, Num, FrameType, FrameData) ->
	gun:ws_send(ConnPid, StreamRef, {FrameType, FrameData}),
	{ok, {FrameType, FrameData}} = receive_ws(ConnPid, StreamRef),
	do_echo_loop(ConnPid, StreamRef, Num - 1, FrameType, FrameData).

send_1_00064KiB(Config) ->
	doc("Send a 64KiB frame."),
	do_send(Config, send_1, 1, 64 * 1024).

send_1_00256KiB(Config) ->
	doc("Send a 256KiB frame."),
	do_send(Config, send_1, 1, 256 * 1024).

send_1_01024KiB(Config) ->
	doc("Send a 1024KiB frame."),
	do_send(Config, send_1, 1, 1024 * 1024).

send_1_04096KiB(Config) ->
	doc("Send a 4096KiB frame."),
	do_send(Config, send_1, 1, 4096 * 1024).

%% Minus one because frames can only get so big.
send_1_16384KiB(Config) ->
	doc("Send a 16384KiB - 1 frame."),
	do_send(Config, send_1, 1, 16384 * 1024 - 1).

send_N_00000B(Config) ->
	doc("Send a 0B frame 10000 times."),
	do_send(Config, send_N, 10000, 0).

send_N_00256B(Config) ->
	doc("Send a 256B frame 10000 times."),
	do_send(Config, send_N, 10000, 256).

send_N_01024B(Config) ->
	doc("Send a 1024B frame 10000 times."),
	do_send(Config, send_N, 10000, 1024).

send_N_04096B(Config) ->
	doc("Send a 4096B frame 10000 times."),
	do_send(Config, send_N, 10000, 4096).

send_N_16384B(Config) ->
	doc("Send a 16384B frame 10000 times."),
	do_send(Config, send_N, 10000, 16384).

%send_N_16384B_10K(Config) ->
%	doc("Send and receive a 16384B frame 10000 times."),
%	do_send(Config, send_N, 10000, 16384).

do_send(Config, What, Num, FrameSize) ->
	{ok, ConnPid, StreamRef} = do_gun_open_ws("/ws_ignore", Config),
	%% Prepare the frame data.
	FrameType = config(frame_type, Config),
	FrameData = case FrameType of
		text -> do_text_data(Config, FrameSize);
		binary -> rand:bytes(FrameSize)
	end,
	%% One frame so the processes are warm before the timed run.
	do_send_loop(ConnPid, StreamRef, 1, FrameType, FrameData),
	{Time, _} = timer:tc(?MODULE, do_send_loop, [ConnPid, StreamRef, Num, FrameType, FrameData]),
	do_log("~-6s ~-6s ~6s: ~8bµs", [What, FrameType, do_format_size(FrameSize), Time]),
	gun:ws_send(ConnPid, StreamRef, close),
	{ok, close} = receive_ws(ConnPid, StreamRef),
	gun_down(ConnPid).

do_send_loop(ConnPid, StreamRef, 0, _, _) ->
   gun:ws_send(ConnPid, StreamRef, {text, <<"CHECK">>}),
   {ok, {text, <<"CHECK">>}} = receive_ws(ConnPid, StreamRef),
   ok;
do_send_loop(ConnPid, StreamRef, Num, FrameType, FrameData) ->
   gun:ws_send(ConnPid, StreamRef, {FrameType, FrameData}),
   do_send_loop(ConnPid, StreamRef, Num - 1, FrameType, FrameData).

tcp_send_N_00000B(Config) ->
	doc("Send a 0B frame 10000 times."),
	do_tcp_send(Config, tcps_N, 10000, 0).

tcp_send_N_00256B(Config) ->
	doc("Send a 256B frame 10000 times."),
	do_tcp_send(Config, tcps_N, 10000, 256).

tcp_send_N_01024B(Config) ->
	doc("Send a 1024B frame 10000 times."),
	do_tcp_send(Config, tcps_N, 10000, 1024).

tcp_send_N_04096B(Config) ->
	doc("Send a 4096B frame 10000 times."),
	do_tcp_send(Config, tcps_N, 10000, 4096).

tcp_send_N_16384B(Config) ->
	doc("Send a 16384B frame 10000 times."),
	do_tcp_send(Config, tcps_N, 10000, 16384).

do_tcp_send(Config, What, Num, FrameSize) ->
	%% Prepare the frame data.
	FrameType = config(frame_type, Config),
	FrameData = case FrameType of
		text -> do_text_data(Config, FrameSize);
		binary -> rand:bytes(FrameSize)
	end,
	%% Mask the data outside the benchmark to avoid influencing the results.
	Mask = 16#37fa213d,
	MaskedFrameData = ws_SUITE:do_mask(FrameData, Mask, <<>>),
	FrameSizeWithHeader = FrameSize + case FrameSize of
		N when N =< 125 -> 6;
		N when N =< 16#ffff -> 8;
		N when N =< 16#7fffffffffffffff -> 14
	end,
	%% Run the benchmark; different function for h1 and h2.
	{Time, Socket} = case config(protocol, Config) of
		http ->
			{ok, Sock} = do_tcp_handshake(Config, #{}),
			{T, _} = timer:tc(?MODULE, do_tcp_send_loop_h1,
				[Sock, Num, FrameType, Mask, MaskedFrameData]),
			{T, Sock};
		http2 ->
			{ok, Sock, StreamWindow} = do_tcp_handshake(Config, #{}),
			{T, _} = timer:tc(?MODULE, do_tcp_send_loop_h2,
				[Sock, 65535, StreamWindow, Num, FrameType, Mask,
					MaskedFrameData, FrameSizeWithHeader]),
			{T, Sock}
	end,
	do_log("~-6s ~-6s ~6s: ~8bµs", [What, FrameType, do_format_size(FrameSize), Time]),
	gen_tcp:close(Socket).

%% Do a prior knowledge handshake.
do_tcp_handshake(Config, LocalSettings) ->
	Protocol = config(protocol, Config),
	case Protocol of
		http ->
			{ok, Socket, _} = ws_SUITE:do_handshake(<<"/ws_ignore">>, Config),
			ok = inet:setopts(Socket, [{active, true}]),
			{ok, Socket};
		http2 ->
			{ok, Socket} = gen_tcp:connect("localhost", config(port, Config), [binary, {active, false}]),
			%% Send a valid preface.
			ok = gen_tcp:send(Socket, [
				"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n",
				cow_http2:settings(LocalSettings)
			]),
			%% Receive the server preface.
			{ok, << Len:24 >>} = gen_tcp:recv(Socket, 3, 1000),
			{ok, << 4:8, 0:40, SettingsPayload:Len/binary >>} = gen_tcp:recv(Socket, 6 + Len, 1000),
			RemoteSettings = cow_http2:parse_settings_payload(SettingsPayload),
			#{enable_connect_protocol := true} = RemoteSettings,
			%% Send the SETTINGS ack.
			ok = gen_tcp:send(Socket, cow_http2:settings_ack()),
			%% Receive the SETTINGS ack.
			{ok, << 0:24, 4:8, 1:8, 0:32 >>} = gen_tcp:recv(Socket, 9, 1000),
			%% Send a CONNECT :protocol request to upgrade the stream to Websocket.
			{ReqHeadersBlock, _} = cow_hpack:encode([
				{<<":method">>, <<"CONNECT">>},
				{<<":protocol">>, <<"websocket">>},
				{<<":scheme">>, <<"http">>},
				{<<":path">>, <<"/ws_ignore">>},
				{<<":authority">>, <<"localhost">>}, %% @todo Correct port number.
				{<<"sec-websocket-version">>, <<"13">>},
				{<<"origin">>, <<"http://localhost">>}
			]),
			ok = gen_tcp:send(Socket, cow_http2:headers(1, nofin, ReqHeadersBlock)),
			%% Receive a 200 response.
			{ok, << Len1:24, 1:8, _:8, 1:32 >>} = gen_tcp:recv(Socket, 9, 1000),
			{ok, RespHeadersBlock} = gen_tcp:recv(Socket, Len1, 1000),
			{RespHeaders, _} = cow_hpack:decode(RespHeadersBlock),
			{_, <<"200">>} = lists:keyfind(<<":status">>, 1, RespHeaders),
			ok = inet:setopts(Socket, [{active, true}]),
			{ok, Socket, maps:get(initial_window_size, RemoteSettings, 65535)}
	end.

do_tcp_send_loop_h1(Socket, 0, _, Mask, _) ->
	MaskedFrameData = ws_SUITE:do_mask(<<"CHECK">>, Mask, <<>>),
	ok = gen_tcp:send(Socket,
		<<1:1, 0:3, 1:4, 1:1, 5:7, Mask:32, MaskedFrameData/binary>>),
	do_tcp_wait_for_check(Socket);
do_tcp_send_loop_h1(Socket, Num, FrameType, Mask, MaskedFrameData) ->
	Len = byte_size(MaskedFrameData),
	LenBits = case Len of
		N when N =< 125 -> << N:7 >>;
		N when N =< 16#ffff -> << 126:7, N:16 >>;
		N when N =< 16#7fffffffffffffff -> << 127:7, N:64 >>
	end,
	Opcode = case FrameType of
		text -> 1;
		binary -> 2
	end,
	FrameHeader = <<1:1, 0:3, Opcode:4, 1:1, LenBits/bits, Mask:32>>,
	ok = gen_tcp:send(Socket, [
		FrameHeader,
		MaskedFrameData
	]),
	do_tcp_send_loop_h1(Socket, Num - 1, FrameType, Mask, MaskedFrameData).

do_tcp_send_loop_h2(Socket, _, _, 0, _, Mask, _, _) ->
	MaskedFrameData = ws_SUITE:do_mask(<<"CHECK">>, Mask, <<>>),
	ok = gen_tcp:send(Socket, cow_http2:data(1, nofin,
		<<1:1, 0:3, 1:4, 1:1, 5:7, Mask:32, MaskedFrameData/binary>>)),
	do_tcp_wait_for_check(Socket);
do_tcp_send_loop_h2(Socket, Conn0, Stream0, Num, FrameType, Mask, MaskedFrameData,
		FrameSizeWithHeader) when Conn0 < FrameSizeWithHeader; Stream0 < FrameSizeWithHeader ->
	%% The remaining window isn't large enough so
	%% we wait for WINDOW_UPDATE frames.
	{Conn, Stream} = do_tcp_wait_window_updates(Socket, Conn0, Stream0),
	do_tcp_send_loop_h2(Socket, Conn, Stream, Num, FrameType, Mask,
		MaskedFrameData, FrameSizeWithHeader);
do_tcp_send_loop_h2(Socket, Conn, Stream, Num, FrameType, Mask, MaskedFrameData,
		FrameSizeWithHeader) ->
	Len = byte_size(MaskedFrameData),
	LenBits = case Len of
		N when N =< 125 -> << N:7 >>;
		N when N =< 16#ffff -> << 126:7, N:16 >>;
		N when N =< 16#7fffffffffffffff -> << 127:7, N:64 >>
	end,
	Opcode = case FrameType of
		text -> 1;
		binary -> 2
	end,
	FrameHeader = <<1:1, 0:3, Opcode:4, 1:1, LenBits/bits, Mask:32>>,
	ok = gen_tcp:send(Socket, cow_http2:data(1, nofin, [
		FrameHeader,
		MaskedFrameData
	])),
	do_tcp_send_loop_h2(Socket, Conn - FrameSizeWithHeader, Stream - FrameSizeWithHeader,
		Num - 1, FrameType, Mask, MaskedFrameData, FrameSizeWithHeader).

do_tcp_wait_window_updates(Socket, Conn, Stream) ->
	receive
		{tcp, Socket, Data} ->
			do_tcp_wait_window_updates_parse(Socket, Conn, Stream, Data)
	after 0 ->
		{Conn, Stream}
	end.

do_tcp_wait_window_updates_parse(Socket, Conn, Stream, Data) ->
	case Data of
		<<4:24, 8:8, 0:8, 0:32, 0:1, Inc:31, Rest/bits>> ->
			do_tcp_wait_window_updates_parse(Socket, Conn + Inc, Stream, Rest);
		<<4:24, 8:8, 0:8, 1:32, 0:1, Inc:31, Rest/bits>> ->
			do_tcp_wait_window_updates_parse(Socket, Conn, Stream + Inc, Rest);
		%% Other frames are not expected.
		<<>> ->
			do_tcp_wait_window_updates(Socket, Conn, Stream)
	end.

server_send_0256B(Config) ->
	doc("Handler pushes 200 binary frames of 256 bytes."),
	case config(frame_type, Config) of
		binary -> do_server_send(Config);
		text -> {skip, "Server-driven send is measured in the binary group."}
	end.

do_server_send(Config) ->
	{ok, ConnPid, StreamRef} = do_gun_open_ws("/ws_flood", Config),
	Rounds = 20,
	do_server_send_once(ConnPid, StreamRef),
	{Time, _} = timer:tc(?MODULE, do_server_send_loop, [ConnPid, StreamRef, Rounds]),
	do_log("~-6s ~-6s ~6s: ~8bµs", [server, binary, "256B", Time]),
	gun:ws_send(ConnPid, StreamRef, close),
	{ok, close} = receive_ws(ConnPid, StreamRef),
	gun_down(ConnPid).

do_server_send_loop(_, _, 0) ->
	ok;
do_server_send_loop(ConnPid, StreamRef, Rounds) ->
	do_server_send_once(ConnPid, StreamRef),
	do_server_send_loop(ConnPid, StreamRef, Rounds - 1).

do_server_send_once(ConnPid, StreamRef) ->
	gun:ws_send(ConnPid, StreamRef, {text, <<"GO">>}),
	do_server_send_recv(ConnPid, StreamRef, 200).

do_server_send_recv(_, _, 0) ->
	ok;
do_server_send_recv(ConnPid, StreamRef, N) ->
	{ok, {binary, <<0:2048>>}} = receive_ws(ConnPid, StreamRef),
	do_server_send_recv(ConnPid, StreamRef, N - 1).

do_tcp_wait_for_check(Socket) ->
	receive
		{tcp, Socket, Data} ->
			case binary:match(Data, <<"CHECK">>) of
				nomatch -> do_tcp_wait_for_check(Socket);
				_ -> ok
			end
	after 5000 ->
		error(timeout)
	end.

echo_frag_text_00256KiB_00064B(Config) ->
	doc("Echo a 256KiB text message sent as 64-byte fragments."),
	do_echo_frag(Config, text, 256 * 1024, 64).

echo_frag_text_00256KiB_04096B(Config) ->
	doc("Echo a 256KiB text message sent as 4096-byte fragments."),
	do_echo_frag(Config, text, 256 * 1024, 4096).

echo_frag_text_00256KiB_65536B(Config) ->
	doc("Echo a 256KiB text message sent as 65536-byte fragments."),
	do_echo_frag(Config, text, 256 * 1024, 65536).

echo_frag_bin_00256KiB_00064B(Config) ->
	doc("Echo a 256KiB binary message sent as 64-byte fragments."),
	do_echo_frag(Config, binary, 256 * 1024, 64).

echo_frag_bin_00256KiB_04096B(Config) ->
	doc("Echo a 256KiB binary message sent as 4096-byte fragments."),
	do_echo_frag(Config, binary, 256 * 1024, 4096).

echo_frag_bin_00256KiB_65536B(Config) ->
	doc("Echo a 256KiB binary message sent as 65536-byte fragments."),
	do_echo_frag(Config, binary, 256 * 1024, 65536).

echo_frag_text_01024KiB_00064B(Config) ->
	doc("Echo a 1024KiB text message sent as 64-byte fragments."),
	do_echo_frag(Config, text, 1024 * 1024, 64).

echo_frag_text_01024KiB_04096B(Config) ->
	doc("Echo a 1024KiB text message sent as 4096-byte fragments."),
	do_echo_frag(Config, text, 1024 * 1024, 4096).

echo_frag_text_01024KiB_65536B(Config) ->
	doc("Echo a 1024KiB text message sent as 65536-byte fragments."),
	do_echo_frag(Config, text, 1024 * 1024, 65536).

echo_frag_bin_01024KiB_00064B(Config) ->
	doc("Echo a 1024KiB binary message sent as 64-byte fragments."),
	do_echo_frag(Config, binary, 1024 * 1024, 64).

echo_frag_bin_01024KiB_04096B(Config) ->
	doc("Echo a 1024KiB binary message sent as 4096-byte fragments."),
	do_echo_frag(Config, binary, 1024 * 1024, 4096).

echo_frag_bin_01024KiB_65536B(Config) ->
	doc("Echo a 1024KiB binary message sent as 65536-byte fragments."),
	do_echo_frag(Config, binary, 1024 * 1024, 65536).

echo_frag_text_04096KiB_04096B(Config) ->
	doc("Echo a 4096KiB text message sent as 4096-byte fragments."),
	do_echo_frag(Config, text, 4096 * 1024, 4096).

echo_frag_text_04096KiB_65536B(Config) ->
	doc("Echo a 4096KiB text message sent as 65536-byte fragments."),
	do_echo_frag(Config, text, 4096 * 1024, 65536).

echo_frag_bin_04096KiB_04096B(Config) ->
	doc("Echo a 4096KiB binary message sent as 4096-byte fragments."),
	do_echo_frag(Config, binary, 4096 * 1024, 4096).

echo_frag_bin_04096KiB_65536B(Config) ->
	doc("Echo a 4096KiB binary message sent as 65536-byte fragments."),
	do_echo_frag(Config, binary, 4096 * 1024, 65536).

%% Minus one because frames can only get so big.
echo_frag_text_16384KiB_04096B(Config) ->
	doc("Echo a 16384KiB - 1 text message sent as 4096-byte fragments."),
	do_echo_frag(Config, text, 16384 * 1024 - 1, 4096).

echo_frag_text_16384KiB_65536B(Config) ->
	doc("Echo a 16384KiB - 1 text message sent as 65536-byte fragments."),
	do_echo_frag(Config, text, 16384 * 1024 - 1, 65536).

echo_frag_bin_16384KiB_04096B(Config) ->
	doc("Echo a 16384KiB - 1 binary message sent as 4096-byte fragments."),
	do_echo_frag(Config, binary, 16384 * 1024 - 1, 4096).

echo_frag_bin_16384KiB_65536B(Config) ->
	doc("Echo a 16384KiB - 1 binary message sent as 65536-byte fragments."),
	do_echo_frag(Config, binary, 16384 * 1024 - 1, 65536).

echo_frag_text_ja_00064KiB_00064B(Config) ->
	doc("Echo a 64KiB Japanese message sent as 64-byte fragments."),
	{ok, Text} = file:read_file(filename:join(config(data_dir, Config), "japanese.txt")),
	do_echo_frag_payload(Config, text, do_text_data1(Text, 65536), 64).

%% 21846 copies of U+3042 are 65538 bytes. 64-byte slices split the 3-byte sequence.
echo_frag_text_split_00064KiB_00064B(Config) ->
	doc("Echo a 64KiB message of U+3042 sent as 64-byte fragments."),
	do_echo_frag_payload(Config, text, binary:copy(<<227, 129, 130>>, 21846), 64).

do_echo_frag(Config, Type, MessageSize, FragSize) ->
	Payload = case Type of
		text -> do_text_data(Config, MessageSize);
		binary -> rand:bytes(MessageSize)
	end,
	do_echo_frag_payload(Config, Type, Payload, FragSize).

do_echo_frag_payload(Config, Type, Payload, FragSize) ->
	{ok, Socket, _Headers} = ws_SUITE:do_handshake(<<"/ws_echo">>, Config),
	MessageSize = byte_size(Payload),
	Opcode = case Type of
		text -> 1;
		binary -> 2
	end,
	Mask = 16#37fa213d,
	Frames = do_echo_frag_frames(Payload, FragSize, Opcode, Mask, true, []),
	{Time, _} = timer:tc(fun() ->
		ok = gen_tcp:send(Socket, Frames),
		{ok, Header} = gen_tcp:recv(Socket, 10, 120000),
		<<1:1, 0:3, Opcode:4, 0:1, 127:7, MessageSize:64>> = Header,
		{ok, Echo} = gen_tcp:recv(Socket, MessageSize, 120000),
		Echo = Payload
	end),
	do_log("~-9s ~-6s ~6s ~6s: ~8bµs",
		[echo_frag, Type, do_format_size(MessageSize), do_format_size(FragSize), Time]),
	gen_tcp:close(Socket).

do_echo_frag_frames(Payload, FragSize, Opcode, Mask, First, Acc) ->
	{Frag, Rest, Fin} = case byte_size(Payload) > FragSize of
		true ->
			<<Frag0:FragSize/binary, Rest0/binary>> = Payload,
			{Frag0, Rest0, 0};
		false ->
			{Payload, <<>>, 1}
	end,
	FrameOpcode = case First of
		true -> Opcode;
		false -> 0
	end,
	Masked = ws_SUITE:do_mask(Frag, Mask, <<>>),
	Len = byte_size(Masked),
	LenBits = case Len of
		N when N =< 125 -> << N:7 >>;
		N when N =< 16#ffff -> << 126:7, N:16 >>;
		N when N =< 16#7fffffffffffffff -> << 127:7, N:64 >>
	end,
	Frame = <<Fin:1, 0:3, FrameOpcode:4, 1:1, LenBits/bits, Mask:32, Masked/binary>>,
	case Rest of
		<<>> ->
			lists:reverse([Frame|Acc]);
		_ ->
			do_echo_frag_frames(Rest, FragSize, Opcode, Mask, false, [Frame|Acc])
	end.

%% Internal.

do_text_data(Config, FrameSize) ->
	do_text_data1(config(text_data, Config), FrameSize).

do_text_data1(LargeText, FrameSize) when byte_size(LargeText) >= FrameSize ->
	binary:part(LargeText, 0, FrameSize);
do_text_data1(LargeText, FrameSize) ->
	do_text_data1(<<LargeText/binary, LargeText/binary>>, FrameSize).

do_format_size(Size) when Size < 1024 ->
	integer_to_list(Size) ++ "B";
do_format_size(Size) when Size < (1024*1024) ->
	integer_to_list(Size div 1024) ++ "KiB";
do_format_size(Size) ->
	integer_to_list(Size div (1024*1024)) ++ "MiB".

do_log(Str, Args) ->
	ct:log(Str, Args),
	io:format(ct_default_gl, Str ++ "~n", Args).
