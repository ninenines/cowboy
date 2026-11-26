%% Handler for the data_delivery_n tests.

-module(ws_delivery_n_h).
-behavior(cowboy_websocket).

-export([init/2]).
-export([websocket_init/1]).
-export([websocket_handle/2]).
-export([websocket_info/2]).

init(Req, Opts) ->
	N = binary_to_integer(cowboy_req:binding(n, Req)),
	Mode = case cowboy_req:binding(mode, Req) of
		undefined -> mailbox;
		<<"passive">> -> passive;
		<<"hold">> -> hold
	end,
	Base = Opts#{data_delivery_n => N},
	WsOpts = case Mode of
		hold -> Base#{data_delivery_flow => 1024};
		_ -> Base
	end,
	{cowboy_websocket, Req, Mode, WsOpts}.

websocket_init(passive) ->
	{[{text, pid_to_list(self())}], passive};
websocket_init(State) ->
	{[], State}.

websocket_handle({text, Data}, mailbox) ->
	{[{text, Data}], mailbox};
websocket_handle({binary, Bin}, hold) ->
	{TestPid, go} = binary_to_term(Bin),
	TestPid ! {holding, self()},
	receive
		release ->
			ok
	after 10000 ->
		error(timeout)
	end,
	{[{text, <<"ok">>}], hold};
websocket_handle({text, <<"one">>}, passive) ->
	{[{active, false}, {text, <<"one">>}], passive};
websocket_handle({text, Data}, passive) ->
	{[{text, Data}], passive};
websocket_handle(Frame, State) ->
	{[Frame], State}.

websocket_info(go_active, passive) ->
	{[{active, true}], passive};
websocket_info(_, State) ->
	{[], State}.
