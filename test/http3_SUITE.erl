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
		{"/", hello_h, []},
		{"/reply", resp_invalid_headers_h, []},
		{"/reply_name", resp_invalid_headers_h, []},
		{"/inform", resp_invalid_headers_h, []},
		{"/stream_reply", resp_invalid_headers_h, []},
		{"/stream_trailers", resp_invalid_headers_h, []},
		{"/switch_protocol", resp_invalid_headers_h, []},
		{"/set_cookie", resp_invalid_headers_h, []},
		{"/set_cookie_bad", resp_invalid_headers_h, []}
	]}
].

invalid_response_headers_reply(Config) ->
	doc("A response field value that is not field-content "
		"resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/reply">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_reply_name(Config) ->
	doc("A response field name that is not a lowercase token "
		"resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/reply_name">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_reply_ignore(Config) ->
	doc("invalid_response_headers ignore sends the field as given."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{invalid_response_headers => ignore}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/reply">>),
		Fields = do_response_fields(StreamRef),
		{<<"x-test">>, <<"bad\r\nvalue">>} = lists:keyfind(<<"x-test">>, 1, Fields)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_inform(Config) ->
	doc("An invalid field in an informational response resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/inform">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_stream_reply(Config) ->
	doc("An invalid field in the headers command resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/stream_reply">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_stream_trailers(Config) ->
	doc("An invalid trailer field resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/stream_trailers">>,
			[{<<"te">>, <<"trailers">>}]),
		[{<<":status">>, <<"200">>}|_] = do_response_fields(StreamRef),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_switch_protocol(Config) ->
	doc("An invalid field on a protocol switch resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/switch_protocol">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_set_cookie(Config) ->
	doc("Each set-cookie element is its own field value."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/set_cookie">>),
		Fields = do_response_fields(StreamRef),
		[<<"id=1; Path=/a b">>, <<"other=2">>] = lists:sort(
			[V || {<<"set-cookie">>, V} <- Fields])
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_set_cookie_bad(Config) ->
	doc("A set-cookie element that is not field-content resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"GET">>, <<"/set_cookie_bad">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_set_cookie_string(Config) ->
	doc("A set-cookie character list or a non-iodata element resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{
		env => #{dispatch => cowboy_router:compile([{'_', []}])},
		stream_handlers => [stream_handler_set_cookie_string_h]
	}),
	try
		{_Conn1, StreamRef1} = do_request(H3Config, <<"GET">>, <<"/set_cookie_string">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef1),
		{_Conn2, StreamRef2} = do_request(H3Config, <<"GET">>, <<"/set_cookie_bad_element">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef2)
	after
		cowboy_test:stop_group(Ref)
	end.

invalid_response_headers_early_error(Config) ->
	doc("An invalid field on an early error resets the stream."),
	Ref = ?FUNCTION_NAME,
	H3Config = do_listen(Ref, Config, #{
		stream_handlers => [stream_handler_invalid_headers_h]
	}),
	try
		{_Conn, StreamRef} = do_request(H3Config, <<"TRACE">>, <<"/">>),
		#{reason := h3_internal_error}
			= rfc9114_SUITE:do_wait_stream_aborted(StreamRef)
	after
		cowboy_test:stop_group(Ref)
	end.

do_listen(Ref, Config, ProtoOpts0) ->
	ProtoOpts = case maps:is_key(env, ProtoOpts0) of
		true -> ProtoOpts0;
		false -> ProtoOpts0#{
			env => #{dispatch => cowboy_router:compile(init_routes(Config))}
		}
	end,
	cowboy_test:init_http3(Ref, ProtoOpts, Config).

do_request(Config, Method, Path) ->
	do_request(Config, Method, Path, []).

do_request(Config, Method, Path, Extra) ->
	#{conn := Conn} = rfc9114_SUITE:do_connect(Config),
	{ok, StreamRef} = quicer:start_stream(Conn, #{}),
	{ok, Encoded, _, _} = cow_qpack:encode_field_section([
		{<<":method">>, Method},
		{<<":scheme">>, <<"https">>},
		{<<":authority">>, <<"localhost">>},
		{<<":path">>, Path}
		|Extra
	], 0, cow_qpack:init(encoder)),
	{ok, _} = quicer:send(StreamRef, [
		<<1>>,
		cow_http3:encode_int(iolist_size(Encoded)),
		Encoded
	], ?QUIC_SEND_FLAG_FIN),
	{Conn, StreamRef}.

do_response_fields(StreamRef) ->
	{ok, Data} = rfc9114_SUITE:do_receive_data(StreamRef),
	{HLenEnc, HLenBits} = rfc9114_SUITE:do_guess_int_encoding(Data),
	<<
		1,
		HLenEnc:2, HLen:HLenBits,
		Encoded:HLen/bytes,
		_Rest/bits
	>> = Data,
	{ok, Fields, _, _} = cow_qpack:decode_field_section(Encoded, 0,
		cow_qpack:init(decoder)),
	Fields.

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
