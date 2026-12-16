-module(sql_bridge_sqlite_worker).
-behaviour(poolboy_worker).
-behaviour(gen_server).

-export([start_link/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2,
         code_change/3]).

-record(state, {conn}).

start_link(Args) ->
    gen_server:start_link(?MODULE, Args, []).

init(Args) ->
    process_flag(trap_exit, true),
    Filename = proplists:get_value(filename, Args),
    BusyTimeout = proplists:get_value(busy_timeout, Args, 5000),
    case esqlite3:open(Filename) of
        {ok, Conn} ->
            ok = esqlite3:exec(Conn, "PRAGMA busy_timeout = " ++ integer_to_list(BusyTimeout)),
            {ok, #state{conn=Conn}};
        {error, _} = Error ->
            {stop, Error}
    end.

handle_call({execute, Sql, Params}, _From, #state{conn=Conn} = State) ->
    {reply, execute(Conn, Sql, Params), State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, #state{conn=Conn}) ->
    try esqlite3:close(Conn) catch _:_ -> ok end,
    ok;
terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

execute(Conn, Sql, Params) ->
    case esqlite3:prepare(Conn, Sql) of
        {ok, Statement} ->
            execute_statement(Conn, Statement, Params);
        {error, Code} ->
            {error, sqlite_error(Conn, Code)}
    end.

execute_statement(Conn, Statement, Params) ->
    Columns = esqlite3:column_names(Statement),
    case esqlite3:bind(Statement, encode_params(Params)) of
        ok ->
            case esqlite3:fetchall(Statement) of
                Rows when is_list(Rows) ->
                    {ok, Columns, Rows, esqlite3:last_insert_rowid(Conn), esqlite3:changes(Conn)};
                {error, Code} ->
                    {error, sqlite_error(Conn, Code)}
            end;
        {error, Code} ->
            {error, sqlite_error(Conn, Code)};
        Other ->
            {error, Other}
    end.

sqlite_error(Conn, Code) ->
    try esqlite3:error_info(Conn) of
        Info -> {Code, maps:get(errmsg, Info, <<>>)}
    catch
        _:_ -> Code
    end.

encode_params(Params) when is_list(Params) ->
    [encode_param(P) || P <- Params];
encode_params(Params) ->
    Params.

encode_param(true) ->
    1;
encode_param(false) ->
    0;
encode_param(undefined) ->
    undefined;
encode_param(null) ->
    undefined;
encode_param(L) when is_list(L) ->
    case unicode:characters_to_binary(L) of
        B when is_binary(B) -> B;
        _ -> L
    end;
encode_param(V) ->
    V.
