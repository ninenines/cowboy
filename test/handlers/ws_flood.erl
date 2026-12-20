%% Push a fixed run of binary frames when the client sends GO.

-module(ws_flood).

-export([init/2]).
-export([websocket_handle/2]).
-export([websocket_info/2]).

init(Req, Opts) when not is_map(Opts) ->
	init(Req, #{});
init(Req, Opts) ->
	{cowboy_websocket, Req, undefined, Opts#{
		data_delivery => relay,
		compress => true
	}}.

websocket_handle({text, <<"GO">>}, State) ->
	Data = <<0:2048>>,
	{lists:duplicate(200, {binary, Data}), State};
websocket_handle(_Frame, State) ->
	{[], State}.

websocket_info(_Info, State) ->
	{[], State}.
