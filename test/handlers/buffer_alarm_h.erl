%% Loop handler that sends one body chunk per message.
%% The test waits on `sent` to see whether flow control acked it.

-module(buffer_alarm_h).

-export([init/2]).
-export([info/3]).

init(Req0, TestPid) ->
	Req = cowboy_req:stream_reply(200, Req0),
	TestPid ! {ready, self()},
	{cowboy_loop, Req, TestPid}.

info({send, From, Data}, Req, TestPid) ->
	cowboy_req:stream_body(Data, nofin, Req),
	From ! sent,
	{ok, Req, TestPid}.
