-module(nova_json_schemas).
-moduledoc """
Nova plugin that validates decoded JSON request bodies against JSON schemas
using [jesse](https://github.com/for-GET/jesse).

A route opts in by setting `json_schema` in its `extra_state` to the schema's
path relative to the main application's `priv` directory. Optional
`jesse_options` in the same map are passed to `jesse:validate/3`.

The plugin needs the body to be decoded into the request's `json` key before
it runs, so `nova_request_plugin` with `decode_json_body => true` must run
first.
""".
-behaviour(nova_plugin).

-export([
    init/0,
    load_local_schemas/0,
    pre_request/4,
    post_request/4,
    plugin_info/0
]).

-include_lib("kernel/include/logger.hrl").

-doc """
Plugin initialisation, called by Nova when the plugin is loaded.

Loads every schema known to `jesse_database`, then calls
`load_local_schemas/0`. Returns an empty plugin state.
""".
-spec init() -> map().
init() ->
    jesse_database:load_all(),
    load_local_schemas(),
    nova_json_schemas_typed:check_apps(),
    #{}.

-doc """
Load every `.json` file under the main application's `priv/schemas`
directory, recursively, into jesse.

Each schema is registered under its path relative to `priv`, for example
`schemas/user/create.json`. Files that cannot be read or decoded are logged
and skipped. If the directory does not exist a warning is logged. Always
returns `ok`; crashes if Nova has no main application configured.
""".
-spec load_local_schemas() -> ok.
load_local_schemas() ->
    {ok, MainApp} = nova:get_main_app(),
    PrivDir = code:priv_dir(MainApp),
    SchemasDir = filename:join([PrivDir, "schemas"]),
    case filelib:is_dir(SchemasDir) of
        true ->
            load_schemas_from_dir(SchemasDir, "schemas");
        false ->
            ?LOG_WARNING("Schemas directory not found: ~s", [SchemasDir])
    end,
    ok.

-doc """
Validate the request body against the route's schema.

Requests without `json_schema` in `extra_state` pass through unchanged. When
a schema is set and the decoded body (`json` key) is valid, returns
`{ok, Req, State}`. When it is invalid the request is stopped with a 400
reply; if the plugin option `render_errors` is `true` the reply body is a
JSON list of the validation errors.

A schema not yet loaded into jesse is read from the main application's
`priv` directory on first use. If the schema is set but the body has not
been decoded, logs an error and returns `{error, body_not_parsed}`.
""".
-spec pre_request(Req :: cowboy_req:req(), Env :: any(), Options :: map(), State :: any()) ->
    {ok, Req0 :: cowboy_req:req(), NewState :: any()}
    | {stop, Req0 :: cowboy_req:req(), NewState :: any()}
    | {error, Reason :: term()}.
pre_request(#{extra_state := #{json_schema := _, json_type := _}} = Req, _Env, _Options, State) ->
    ?LOG_ERROR(#{
        msg => ~"route sets both json_schema and json_type", path => maps:get(path, Req, undefined)
    }),
    {stop, cowboy_req:reply(500, Req), State};
pre_request(#{extra_state := #{json_type := JsonType}} = Req, _Env, Options, State) ->
    nova_json_schemas_typed:pre_request(Req, JsonType, Options, State);
pre_request(
    Req = #{extra_state := #{json_schema := SchemaLocation} = Extra, json := JSON},
    _Env,
    Options,
    State
) ->
    JesseOpts = maps:get(jesse_options, Extra, []),
    case validate_json(SchemaLocation, JSON, JesseOpts) of
        ok ->
            ?LOG_DEBUG("Schema validation on JSON body successful"),
            {ok, Req, State};
        {error, Errors} ->
            ?LOG_DEBUG("Got validation-errors on JSON body. Errors: ~p", [Errors]),
            case maps:get(render_errors, Options, false) of
                true ->
                    ?LOG_DEBUG("Rendering validation-errors and send back to requester"),
                    Req0 = cowboy_req:set_resp_headers(
                        #{<<"content-type">> => <<"application/json">>}, Req
                    ),
                    ErrorStruct = render_error(Errors),
                    ErrorJson = json:encode(ErrorStruct),
                    Req1 = cowboy_req:set_resp_body(ErrorJson, Req0),
                    Req2 = cowboy_req:reply(400, Req1),
                    {stop, Req2, State};
                _ ->
                    ?LOG_DEBUG(
                        "render_errors-option not set for plugin nova_json_schemas - returning plain 400-status to requester"
                    ),
                    Req0 = cowboy_req:reply(400, Req),
                    {stop, Req0, State}
            end
    end;
pre_request(#{extra_state := #{json_schema := _SchemaLocation}}, _Env, _Options, _State) ->
    ?LOG_ERROR(
        "JSON Schema is set in 'extra_state' but body have not yet been parsed - rearrange your plugins so that JSON plugin is ran before this.."
    ),
    {error, body_not_parsed};
pre_request(Req, _Env, _Options, State) ->
    {ok, Req, State}.

-doc "Does nothing; returns `{ok, Req, State}`.".
-spec post_request(Req :: cowboy_req:req(), Env :: any(), Options :: map(), State :: any()) ->
    {ok, Req0 :: cowboy_req:req(), NewState :: any()}.
post_request(Req, _Env, _Options, State) ->
    {ok, Req, State}.

-doc "Return the plugin's title, version, authors and supported options.".
-spec plugin_info() ->
    #{
        title := binary(),
        version := binary(),
        url := binary(),
        authors := [binary()],
        description := binary(),
        options := [{Key :: atom(), OptionDescription :: binary()}]
    }.
plugin_info() ->
    #{
        title => <<"Nova JSON Schema plugin">>,
        version => version(),
        url => <<"https://github.com/novaframework/nova_json_schemas">>,
        authors => [<<"Niclas Axelsson <niclas@burbas.se>">>],
        description =>
            <<"Validates JSON request bodies against JSON schemas using jesse, or decodes them into Erlang types using spectra">>,
        options => [
            {render_errors, <<"If true, validation errors are returned as JSON to the requester">>},
            {max_body_length,
                <<"json_type routes: reply 413 to a body longer than this many bytes, or infinity (default 1 000 000)">>}
        ]
    }.

version() ->
    case application:get_key(nova_json_schemas, vsn) of
        {ok, Vsn} -> list_to_binary(Vsn);
        undefined -> ~"unknown"
    end.

validate_json(SchemaLocation, Json, JesseOpts) ->
    case jesse:validate(SchemaLocation, Json, JesseOpts) of
        {error, {database_error, _, schema_not_found}} ->
            %% Load the schema
            {ok, MainApp} = nova:get_main_app(),
            PrivDir = code:priv_dir(MainApp),
            SchemaLocation0 = filename:join([PrivDir, SchemaLocation]),
            {ok, Filecontent} = file:read_file(SchemaLocation0),
            Schema = json:decode(Filecontent),
            jesse:add_schema(SchemaLocation, Schema),
            validate_json(SchemaLocation, Json, JesseOpts);
        {error, ValidationError} ->
            {error, ValidationError};
        {ok, _} ->
            ok
    end.

render_error([]) ->
    [];
render_error([{data_invalid, FieldInfo, Type, ActualValue, Field} | Tl]) ->
    [
        #{
            error_context => schema_violation,
            field_info => to_json_safe(FieldInfo),
            error_type => to_json_safe(Type),
            actual_value => to_json_safe(ActualValue),
            expected_value => to_json_safe(Field)
        }
        | render_error(Tl)
    ].

%% @doc Convert arbitrary Erlang terms to JSON-safe values.
%% json:encode/1 cannot encode tuples, pids, refs, etc.
-spec to_json_safe(term()) -> term().
to_json_safe(V) when is_binary(V) -> V;
to_json_safe(V) when is_atom(V) -> V;
to_json_safe(V) when is_number(V) -> V;
to_json_safe(V) when is_list(V) -> [to_json_safe(E) || E <- V];
to_json_safe(V) when is_map(V) ->
    maps:fold(fun(K, Val, Acc) -> Acc#{to_json_safe(K) => to_json_safe(Val)} end, #{}, V);
to_json_safe(V) ->
    iolist_to_binary(io_lib:format("~tp", [V])).

load_schemas_from_dir(Dir, RelativePrefix) ->
    case file:list_dir(Dir) of
        {ok, Files} ->
            lists:foreach(
                fun(File) ->
                    FilePath = filename:join([Dir, File]),
                    RelativePath = filename:join([RelativePrefix, File]),
                    case filelib:is_dir(FilePath) of
                        true ->
                            load_schemas_from_dir(FilePath, RelativePath);
                        false ->
                            case filename:extension(File) of
                                ".json" ->
                                    load_schema_file(FilePath, RelativePath);
                                _ ->
                                    ok
                            end
                    end
                end,
                Files
            );
        {error, Reason} ->
            ?LOG_ERROR("Failed to list directory ~s: ~p", [Dir, Reason])
    end.

load_schema_file(FilePath, RelativePath) ->
    case file:read_file(FilePath) of
        {ok, FileContent} ->
            try json:decode(FileContent) of
                Schema ->
                    jesse:add_schema(RelativePath, Schema),
                    ?LOG_DEBUG("Loaded JSON schema: ~s", [RelativePath])
            catch
                error:Reason ->
                    ?LOG_ERROR("Failed to decode JSON schema ~s: ~p", [FilePath, Reason])
            end;
        {error, Reason} ->
            ?LOG_ERROR("Failed to read schema file ~s: ~p", [FilePath, Reason])
    end.
