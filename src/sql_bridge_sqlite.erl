-module(sql_bridge_sqlite).
-behaviour(sql_bridge_adapter).

-export([start/0,
         connect/5,
         query/4,
         schema_db_column/0,
         encode/1,
         start_transaction/1,
         commit_transaction/1,
         rollback_transaction/1,
         with_transaction/2,
         wrap_field/1,
         primary_key/2,
         is_auto_increment/3,
         field_type/3,
         table_fields/2,
         field_exists/3
        ]).

start() ->
    _ = application:ensure_all_started(poolboy),
    _ = application:ensure_all_started(esqlite),
    ok.

connect(DB, _User, _Pass, _Host, _Port) when is_atom(DB) ->
    File = database_file(DB),
    BusyTimeout = sql_bridge_utils:get_env(sqlite_busy_timeout, 5000),
    WorkerArgs = [{filename, File}, {busy_timeout, BusyTimeout}],
    sql_bridge_utils:start_poolboy_pool(DB, WorkerArgs, sql_bridge_sqlite_worker),
    ok.

-define(DEFAULT_EXT, ".sqlite3").
-define(DB_EXTENSIONS, [?DEFAULT_EXT, ".sqlite", ".db"]).

database_file(DB) ->
    Name = sql_bridge_utils:to_string(DB),
    Dir = sql_bridge_utils:get_env(sqlite_dir, "."),

    %Name = maybe_add_extension(Name0),
    Path = case filename:pathtype(Name) of
        absolute ->
            Name;
        _ ->
            Dir = sql_bridge_utils:to_string(sql_bridge_utils:get_env(sqlite_dir, ".")),
            filename:join(Dir, Name)
    end,

    case check_for_existing_db_file(Path) of
        {ok, FinalPath} -> FinalPath;
        {not_found, File} ->
            exit({no_db_file_found, File});
        {ext_search_failed, File} ->
            exit({no_db_file_found, File})
    end.


add_default_extension(Name) ->
    Name ++ ?DEFAULT_EXT.

check_for_existing_db_file(FN) ->
    Ext = string:to_lower(filename:extension(FN)),
    case lists:member(Ext, ?DB_EXTENSIONS) of
        true ->
            case filelib:is_regular(FN) of
                true ->
                    {ok, FN};
                false ->
                    {not_found, FN}
            end;
        false ->
            case check_for_existing_db_file(FN, ?DB_EXTENSIONS) of
                {ok, FinalName} ->
                    {ok, FinalName};
                undefined ->
                    {ext_search_failed, FN}
            end
    end.

                        
check_for_existing_db_file(FilenameNoExt, []) ->
    undefined;
check_for_existing_db_file(FilenameNoExt, [Ext|Exts]) ->
    Name = FilenameNoExt ++ Ext,
    case filelib:is_regular(Name) of
        true -> {ok, Name};
        false -> check_for_existing_db_file(FilenameNoExt, Exts)
    end.
    
    

query(Type, DB, Q, ParamList) ->
    try query_catched(Type, DB, Q, ParamList)
    catch
        exit:{noproc, _} ->
            {error, no_pool}
    end.

query_catched(Type, DB, Q, ParamList) ->
    {Q2, ParamList2} = maybe_replace_tokens(Q, ParamList),
    ToRun = fun(Worker) ->
        gen_server:call(Worker, {execute, Q2, ParamList2})
    end,
    case sql_bridge_utils:with_poolboy_pool(DB, ToRun) of
        {ok, Columns, Rows, LastInsertId, Changes} ->
            {ok, format_result(Type, Columns, Rows, LastInsertId, Changes)};
        {error, Reason} ->
            {error, Reason}
    end.

maybe_replace_tokens(Q, ParamList) ->
    case sql_bridge_utils:replacement_token() of
        mysql -> {Q, ParamList};
        postgres -> sql_bridge_utils:token_postgres_to_mysql(Q, ParamList)
    end.

format_result(none, _Columns, _Rows, _LastInsertId, _Changes) ->
    ok;
format_result(insert, _Columns, _Rows, LastInsertId, _Changes) ->
    LastInsertId;
format_result(update, _Columns, _Rows, _LastInsertId, Changes) ->
    Changes;
format_result(delete, _Columns, _Rows, _LastInsertId, Changes) ->
    Changes;
format_result(Type, Columns, Rows, _LastInsertId, _Changes) ->
    format_rows(Type, Columns, Rows).

format_rows(list, _Columns, Rows) ->
    [format_row(Row) || Row <- Rows];
format_rows(tuple, _Columns, Rows) ->
    [list_to_tuple(format_row(Row)) || Row <- Rows];
format_rows(proplist, Columns, Rows) ->
    Cols = column_atoms(Columns),
    [[{Col, normalize_value(Val)} || {Col, Val} <- lists:zip(Cols, Row)] || Row <- Rows];
format_rows(dict, Columns, Rows) ->
    Cols = column_atoms(Columns),
    [dict:from_list([{Col, normalize_value(Val)} || {Col, Val} <- lists:zip(Cols, Row)]) || Row <- Rows];
format_rows(map, Columns, Rows) ->
    Cols = column_atoms(Columns),
    [maps:from_list([{Col, normalize_value(Val)} || {Col, Val} <- lists:zip(Cols, Row)]) || Row <- Rows].

format_row(Row) ->
    [normalize_value(V) || V <- Row].

column_atoms(Columns) ->
    [binary_to_atom(Col, utf8) || Col <- Columns].

normalize_value(undefined) ->
    undefined;
normalize_value(V) when is_binary(V) ->
    sql_bridge_stringify:maybe_string(V);
normalize_value(V) ->
    V.

start_transaction(DB) ->
    sql_bridge_utils:checkout_pool(DB),
    query(none, DB, "BEGIN", []),
    ok.

rollback_transaction(DB) ->
    query(none, DB, "ROLLBACK", []),
    sql_bridge_utils:checkin_pool(DB),
    ok.

commit_transaction(DB) ->
    query(none, DB, "COMMIT", []),
    sql_bridge_utils:checkin_pool(DB),
    ok.

with_transaction(DB, Fun) ->
    start_transaction(DB),
    try Fun() of
        Res ->
            commit_transaction(DB),
            Res
    catch
        Error:Class:ST ->
            ErrMsg = [{Error, Class}, ST],
            logger:warning("Errored Query: ~p", [ErrMsg]),
            rollback_transaction(DB),
            {error, ErrMsg}
    end.

schema_db_column() ->
    "database".

encode(true) ->
    <<"1">>;
encode(false) ->
    <<"0">>;
encode(undefined) ->
    <<"NULL">>;
encode(A) when is_atom(A) ->
    encode(atom_to_list(A));
encode(I) when is_integer(I) ->
    integer_to_binary(I);
encode(F) when is_float(F) ->
    list_to_binary(float_to_list(F));
encode(B) when is_binary(B) ->
    <<"'", (escape_binary(B))/binary, "'">>;
encode(L) when is_list(L) ->
    encode(unicode:characters_to_binary(L)).

escape_binary(B) ->
    escape_binary(B, <<>>).

escape_binary(<<>>, Acc) ->
    Acc;
escape_binary(<<$', Rest/binary>>, Acc) ->
    escape_binary(Rest, <<Acc/binary, "''">>);
escape_binary(<<C, Rest/binary>>, Acc) ->
    escape_binary(Rest, <<Acc/binary, C>>).

wrap_field(V) ->
    Name = sql_bridge_utils:to_string(V),
    "\"" ++ escape_identifier(Name) ++ "\"".

escape_identifier([]) ->
    [];
escape_identifier([$" | Rest]) ->
    [$", $" | escape_identifier(Rest)];
escape_identifier([C | Rest]) ->
    [C | escape_identifier(Rest)].

primary_key(DB, Table) ->
    [P1] = sql_bridge_utils:create_placeholders(1),
    SQL = ["select name from pragma_table_info(", P1, ") where pk > 0 order by pk"],
    case sql_bridge:db_q(list, DB, SQL, [Table]) of
        [[Name]] -> sql_bridge_utils:to_atom(Name);
        _ -> undefined
    end.

is_auto_increment(DB, Table, Field) ->
    [P1] = sql_bridge_utils:create_placeholders(1),
    SQL = ["select name, type, pk from pragma_table_info(", P1, ")"],
    Rows = sql_bridge:db_q(list, DB, SQL, [Table]),
    PrimaryKeys = [[Name, Type] || [Name, Type, Pk] <- Rows, Pk > 0],
    case PrimaryKeys of
        [[Name, Type]] ->
            same_name(Name, Field) andalso
                string:uppercase(string:trim(sql_bridge_utils:to_string(Type))) =:= "INTEGER" andalso
                not has_primary_key_index(DB, Table);
        _ ->
            false
    end.

has_primary_key_index(DB, Table) ->
    [P1, P2] = sql_bridge_utils:create_placeholders(2),
    SQL = ["select count(*) from pragma_index_list(", P1, ") where origin = ", P2],
    case sql_bridge:db_q(list, DB, SQL, [Table, <<"pk">>]) of
        [[Count]] -> Count > 0;
        _ -> false
    end.

same_name(A, B) ->
    sql_bridge_utils:to_string(A) =:= sql_bridge_utils:to_string(B).

field_type(DB, Table, Field) ->
    [P1, P2] = sql_bridge_utils:create_placeholders(2),
    SQL = ["select type from pragma_table_info(", P1, ") where name = ", P2],
    case sql_bridge:db_q(list, DB, SQL, [Table, Field]) of
        [] -> undefined;
        [[Type]] -> parse_field_type(sql_bridge_utils:to_string(Type))
    end.

parse_field_type(Type0) ->
    Type = string:lowercase(string:trim(Type0)),
    TextRE = "^(varchar|char|character varying|character|varying character|nvarchar|nchar)\\s*(?:\\(\\s*([0-9]+)\\s*\\))?$",
    case re:run(Type, TextRE, [{capture, all_but_first, list}]) of
        {match, [_, Len]} -> {text, list_to_integer(Len)};
        {match, [_]} -> {text, 50};
        nomatch ->
            IntRE = "^(tinyint|smallint|mediumint|int|integer|bigint|int1|int2|int3|int4|int8)\\s*(?:\\(\\s*[0-9]+\\s*\\))?(?:\\s+(unsigned))?$",
            case re:run(Type, IntRE, [{capture, all_but_first, list}]) of
                {match, [Base]} -> {integer, sql_bridge_utils:int_ranges(int_range_key(Base, false))};
                {match, [Base, _Unsigned]} -> {integer, sql_bridge_utils:int_ranges(int_range_key(Base, true))};
                nomatch -> parse_other_field_type(Type)
            end
    end.

parse_other_field_type("uuid") -> {uuid, undefined};
parse_other_field_type("text") -> {text, 50};
parse_other_field_type("tinytext") -> {text, 50};
parse_other_field_type("mediumtext") -> {text, 50};
parse_other_field_type("longtext") -> {text, 50};
parse_other_field_type("clob") -> {text, 50};
parse_other_field_type("blob") -> {text, 50};
parse_other_field_type("tinyblob") -> {text, 50};
parse_other_field_type("mediumblob") -> {text, 50};
parse_other_field_type("longblob") -> {text, 50};
parse_other_field_type(_) -> undefined.


int_range_key("tinyint", false) -> int1;
int_range_key("tinyint", true) -> uint1;
int_range_key("smallint", false) -> int2;
int_range_key("smallint", true) -> uint2;
int_range_key("mediumint", false) -> int3;
int_range_key("mediumint", true) -> uint3;
int_range_key("int", false) -> int4;
int_range_key("int", true) -> uint4;
int_range_key("integer", false) -> int4;
int_range_key("integer", true) -> uint4;
int_range_key("bigint", false) -> int8;
int_range_key("bigint", true) -> uint8;

int_range_key("int1", false) -> int1;
int_range_key("int1", true) -> uint1;
int_range_key("int2", false) -> int2;
int_range_key("int2", true) -> uint2;
int_range_key("int3", false) -> int3;
int_range_key("int3", true) -> uint3;
int_range_key("int4", false) -> int4;
int_range_key("int4", true) -> uint4;
int_range_key("int8", false) -> int8;
int_range_key("int8", true) -> uint8.

table_fields(DB, Table) ->
    [P1] = sql_bridge_utils:create_placeholders(1),
    SQL = ["select name from pragma_table_info(", P1, ") order by cid"],
    [sql_bridge_utils:to_atom(Name) || [Name] <- sql_bridge:db_q(list, DB, SQL, [Table])].

field_exists(DB, Table, Field) ->
    [P1, P2] = sql_bridge_utils:create_placeholders(2),
    SQL = ["select name from pragma_table_info(", P1, ") where name = ", P2],
    sql_bridge:db_q(list, DB, SQL, [Table, Field]) =/= [].
