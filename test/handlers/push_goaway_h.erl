%% Push a body that stays queued while the client window is closed.

-module(push_goaway_h).

-export([init/2]).

init(Req0, Opts) ->
	case cowboy_req:path(Req0) of
		<<"/push">> ->
			Test = cowboy_req:header(<<"x-test">>, Req0),
			cowboy_req:push("/blob", #{<<"x-test">> => Test}, Req0),
			{ok, cowboy_req:reply(200, #{}, <<"ok">>, Req0), Opts};
		<<"/blob">> ->
			TestPid = list_to_pid(binary_to_list(
				cowboy_req:header(<<"x-test">>, Req0))),
			%% One max-size frame is sent by the window update.
			%% 100 bytes remain, under a 200-byte stream buffer.
			Body = binary:copy(<<$a>>, 16384 + 100),
			Req = cowboy_req:reply(200, #{}, Body, Req0),
			TestPid ! pushed_body,
			{ok, Req, Opts}
	end.
