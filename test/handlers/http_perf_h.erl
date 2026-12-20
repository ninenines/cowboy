%% Bodies for http_perf_SUITE. Payloads are stored in persistent_term
%% so the handler does not build them per request.

-module(http_perf_h).

-export([init/2]).

init(Req, What) when What =:= text64; What =:= text8; What =:= rand8 ->
	Body = persistent_term:get({http_perf_SUITE, What}),
	{ok, cowboy_req:reply(200, #{}, Body, Req), What};
init(Req0, stream) ->
	Body = persistent_term:get({http_perf_SUITE, text64}),
	Req = cowboy_req:stream_reply(200, Req0),
	stream(Req, Body),
	{ok, Req, stream}.

stream(Req, Body) ->
	<<Chunk:8192/binary, Rest/binary>> = Body,
	case Rest of
		<<>> ->
			cowboy_req:stream_body(Chunk, fin, Req);
		_ ->
			cowboy_req:stream_body(Chunk, nofin, Req),
			stream(Req, Rest)
	end.
