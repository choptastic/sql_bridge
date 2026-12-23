-module(sql_bridge_app).
-behaviour(application).

-export([start/2, stop/1]).

start(_StartType, _StartArgs) ->
	Result = sql_bridge_sup:start_link(),
    sql_bridge:build_stringify(),
    sql_bridge:build_alias(),
    %% For UUID generation (if using auto-generation in Erlang)
    quickrand:seed(),
    ok = sql_bridge:start_adapter(),
    Result.

stop(_State) ->
        ok.

