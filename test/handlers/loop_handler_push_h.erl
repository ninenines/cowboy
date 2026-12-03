%% This module implements a loop handler that pushes a
%% resource after a delay and then stays up. The push
%% must not restart the connection idle timeout.

-module(loop_handler_push_h).

-export([init/2]).
-export([info/3]).
-export([terminate/3]).

init(Req, _) ->
	erlang:send_after(2000, self(), push),
	{cowboy_loop, Req, undefined}.

info(push, Req, State) ->
	%% The pushed response may end immediately. Creating the
	%% promised stream is what must not restart the idle timeout.
	_ = cowboy_req:push("/static/style.css",
		#{<<"accept">> => <<"text/css">>}, Req),
	{ok, Req, State}.

terminate(_, _, _) ->
	ok.
