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

%% Non-normative HTTP/3 behavior. Limits and other choices the
%% RFCs leave to the implementation. Normative checks stay in
%% the rfc*_SUITE modules.

-module(http3_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [doc/1]).

-ifdef(CORRAL).

-include_lib("quicer/include/quicer.hrl").

all() ->
	[{group, h3}].

groups() ->
	%% @todo Enable parallel tests but for this issues in the
	%% QUIC accept loop need to be figured out (can't connect
	%% concurrently somehow, no backlog?).
	[{h3, [], ct_helper:all(?MODULE)}].

init_routes(_) -> [
	{"localhost", [
		{"/", hello_h, []}
	]}
].

max_authority_length_authority_pseudo_header(Config) ->
	doc("Confirm the max_authority_length option correctly limits "
		"the length of the authority component in the :authority "
		"pseudo-header. (RFC9114 4.3.1)"),
	Ref = ?FUNCTION_NAME,
	H3Config = cowboy_test:init_http3(Ref, #{
		env => #{dispatch => cowboy_router:compile(init_routes(Config))},
		max_authority_length => 9
	}, Config),
	try
		%% At the limit.
		#{conn := Conn1} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef1} = quicer:start_stream(Conn1, #{}),
		{ok, Encoded1, _EncData1, _EncSt1} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		], 0, cow_qpack:init(encoder)),
		{ok, _} = quicer:send(StreamRef1, [
			<<1>>,
			cow_http3:encode_int(iolist_size(Encoded1)),
			Encoded1
		], ?QUIC_SEND_FLAG_FIN),
		#{headers := #{<<":status">> := <<"200">>}}
			= rfc9114_SUITE:do_receive_response(StreamRef1),
		%% Over the limit.
		#{conn := Conn2} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef2} = quicer:start_stream(Conn2, #{}),
		{ok, Encoded2, _EncData2, _EncSt2} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":authority">>, <<"localhostx">>},
			{<<":path">>, <<"/">>}
		], 0, cow_qpack:init(encoder)),
		{ok, _} = quicer:send(StreamRef2, [
			<<1>>,
			cow_http3:encode_int(iolist_size(Encoded2)),
			Encoded2
		], ?QUIC_SEND_FLAG_FIN),
		#{reason := h3_message_error} = rfc9114_SUITE:do_wait_stream_aborted(StreamRef2)
	after
		cowboy_test:stop_group(Ref)
	end.

max_authority_length_host_header(Config) ->
	doc("Confirm the max_authority_length option correctly limits "
		"the length of the authority component in the host header. "
		"(RFC9114 4.3.1, RFC9110 7.2)"),
	Ref = ?FUNCTION_NAME,
	H3Config = cowboy_test:init_http3(Ref, #{
		env => #{dispatch => cowboy_router:compile(init_routes(Config))},
		max_authority_length => 9
	}, Config),
	try
		%% At the limit.
		#{conn := Conn1} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef1} = quicer:start_stream(Conn1, #{}),
		{ok, Encoded1, _EncData1, _EncSt1} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":path">>, <<"/">>},
			{<<"host">>, <<"localhost">>}
		], 0, cow_qpack:init(encoder)),
		{ok, _} = quicer:send(StreamRef1, [
			<<1>>,
			cow_http3:encode_int(iolist_size(Encoded1)),
			Encoded1
		], ?QUIC_SEND_FLAG_FIN),
		#{headers := #{<<":status">> := <<"200">>}}
			= rfc9114_SUITE:do_receive_response(StreamRef1),
		%% Over the limit.
		#{conn := Conn2} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef2} = quicer:start_stream(Conn2, #{}),
		{ok, Encoded2, _EncData2, _EncSt2} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":path">>, <<"/">>},
			{<<"host">>, <<"localhostx">>}
		], 0, cow_qpack:init(encoder)),
		{ok, _} = quicer:send(StreamRef2, [
			<<1>>,
			cow_http3:encode_int(iolist_size(Encoded2)),
			Encoded2
		], ?QUIC_SEND_FLAG_FIN),
		#{reason := h3_message_error} = rfc9114_SUITE:do_wait_stream_aborted(StreamRef2)
	after
		cowboy_test:stop_group(Ref)
	end.

max_headers(Config) ->
	doc("The number of fields in a header or trailer block is limited "
		"by max_headers. Each block is counted on its own. "
		"(RFC9110 5.4, RFC9114 10.5)"),
	Ref = ?FUNCTION_NAME,
	H3Config = cowboy_test:init_http3(Ref, #{
		env => #{dispatch => cowboy_router:compile(init_routes(Config))},
		max_headers => 4
	}, Config),
	try
		%% Four pseudo-header fields, at the limit.
		#{conn := Conn1} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef1} = quicer:start_stream(Conn1, #{}),
		{ok, Encoded1, _EncData1, _EncSt1} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		], 0, cow_qpack:init(encoder)),
		{ok, _} = quicer:send(StreamRef1, [
			<<1>>,
			cow_http3:encode_int(iolist_size(Encoded1)),
			Encoded1
		], ?QUIC_SEND_FLAG_FIN),
		#{headers := #{<<":status">> := <<"200">>}}
			= rfc9114_SUITE:do_receive_response(StreamRef1),
		%% Five fields, over the limit.
		#{conn := Conn2} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef2} = quicer:start_stream(Conn2, #{}),
		{ok, Encoded2, _EncData2, _EncSt2} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>},
			{<<"x-test">>, <<"1">>}
		], 0, cow_qpack:init(encoder)),
		{ok, _} = quicer:send(StreamRef2, [
			<<1>>,
			cow_http3:encode_int(iolist_size(Encoded2)),
			Encoded2
		], ?QUIC_SEND_FLAG_FIN),
		#{reason := h3_excessive_load} = rfc9114_SUITE:do_wait_connection_closed(Conn2),
		%% Four trailer fields, at the limit, on a new block.
		#{conn := Conn3} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef3} = quicer:start_stream(Conn3, #{}),
		{ok, EncodedH3, _EncData3, EncSt3} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		], 0, cow_qpack:init(encoder)),
		{ok, EncodedT3, _EncData4, _EncSt3} = cow_qpack:encode_field_section([
			{<<"t1">>, <<"a">>},
			{<<"t2">>, <<"b">>},
			{<<"t3">>, <<"c">>},
			{<<"t4">>, <<"d">>}
		], 0, EncSt3),
		{ok, _} = quicer:send(StreamRef3, [
			<<1>>,
			cow_http3:encode_int(iolist_size(EncodedH3)),
			EncodedH3,
			<<1>>,
			cow_http3:encode_int(iolist_size(EncodedT3)),
			EncodedT3
		], ?QUIC_SEND_FLAG_FIN),
		#{headers := #{<<":status">> := <<"200">>}}
			= rfc9114_SUITE:do_receive_response(StreamRef3),
		%% Five trailer fields, over the limit.
		#{conn := Conn4} = rfc9114_SUITE:do_connect(H3Config),
		{ok, StreamRef4} = quicer:start_stream(Conn4, #{}),
		{ok, EncodedH4, _EncData5, EncSt4} = cow_qpack:encode_field_section([
			{<<":method">>, <<"GET">>},
			{<<":scheme">>, <<"https">>},
			{<<":authority">>, <<"localhost">>},
			{<<":path">>, <<"/">>}
		], 0, cow_qpack:init(encoder)),
		{ok, EncodedT4, _EncData6, _EncSt4} = cow_qpack:encode_field_section([
			{<<"t1">>, <<"a">>},
			{<<"t2">>, <<"b">>},
			{<<"t3">>, <<"c">>},
			{<<"t4">>, <<"d">>},
			{<<"t5">>, <<"e">>}
		], 0, EncSt4),
		{ok, _} = quicer:send(StreamRef4, [
			<<1>>,
			cow_http3:encode_int(iolist_size(EncodedH4)),
			EncodedH4,
			<<1>>,
			cow_http3:encode_int(iolist_size(EncodedT4)),
			EncodedT4
		], ?QUIC_SEND_FLAG_FIN),
		#{reason := h3_excessive_load} = rfc9114_SUITE:do_wait_connection_closed(Conn4)
	after
		cowboy_test:stop_group(Ref)
	end.

-else.

all() -> [].

-endif.
