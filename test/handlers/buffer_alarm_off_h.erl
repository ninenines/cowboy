%% Counts connection_buffer_full off alarms, then forwards.

-module(buffer_alarm_off_h).
-behavior(cowboy_stream).

-export([init/3]).
-export([data/4]).
-export([info/3]).
-export([terminate/3]).
-export([early_error/5]).

init(StreamID, Req, Opts) ->
	{Commands, Next} = cowboy_stream:init(StreamID, Req, Opts),
	{Commands, {maps:get(alarm_pid, Opts), Next}}.

data(StreamID, IsFin, Data, {Pid, Next0}) ->
	{Commands, Next} = cowboy_stream:data(StreamID, IsFin, Data, Next0),
	{Commands, {Pid, Next}}.

info(StreamID, Info, {Pid, Next0}) ->
	case Info of
		{alarm, connection_buffer_full, off} ->
			Pid ! {alarm_off, StreamID};
		_ ->
			ok
	end,
	{Commands, Next} = cowboy_stream:info(StreamID, Info, Next0),
	{Commands, {Pid, Next}}.

terminate(StreamID, Reason, {_, Next}) ->
	cowboy_stream:terminate(StreamID, Reason, Next).

early_error(StreamID, Reason, PartialReq, Resp, Opts) ->
	cowboy_stream:early_error(StreamID, Reason, PartialReq, Resp, Opts).
