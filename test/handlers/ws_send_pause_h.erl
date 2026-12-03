%% Handler for the relay send-ack tests.
%%
%% {send, Data} produces one frame. A later loop turn tells
%% the test, after transport_send has received the ack.

-module(ws_send_pause_h).
-behavior(cowboy_websocket).

-export([init/2]).
-export([websocket_handle/2]).
-export([websocket_info/2]).
-export([terminate/3]).

init(Req, Opts) ->
	{cowboy_websocket, Req, undefined, Opts}.

websocket_handle({binary, Bin}, _) ->
	TestPid = binary_to_term(Bin),
	TestPid ! {ready, self()},
	{[], TestPid};
websocket_handle(_Frame, State) ->
	{[], State}.

websocket_info({send, Data}, TestPid) ->
	self() ! {relay_sent, TestPid},
	{[{binary, Data}], TestPid};
websocket_info(close, TestPid) ->
	{[{close, 1000, <<>>}], TestPid};
websocket_info({relay_sent, TestPid}, TestPid) ->
	TestPid ! sent,
	{[], TestPid};
websocket_info(_, State) ->
	{[], State}.

terminate({error, timeout}, _, TestPid) when is_pid(TestPid) ->
	TestPid ! {terminated, {error, timeout}},
	ok;
terminate(_, _, _) ->
	ok.
