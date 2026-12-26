-module(nova_json_schemas_typed).
-moduledoc """
The `json_type` mode of `nova_json_schemas`.

A route with `extra_state => #{json_type => {Module, Type}}` gets its JSON body
decoded by [spectra](https://hex.pm/packages/spectra) into the Erlang term the
type describes. The term is put on the request as `typed_body`. A body that does
not match the type is answered with a `400`, and a body longer than
`max_body_length` bytes with a `413`.
""".

-export([
    pre_request/4,
    check_apps/0,
    check_routes/1,
    render/1
]).

-include_lib("kernel/include/logger.hrl").
-include_lib("spectra/include/spectra.hrl").

-define(MAX_POINTER, 256).
-define(MAX_BODY_LENGTH, 1000000).
-define(CHUNK_LENGTH, 64000).

-doc "A route's `json_type`: a module and the name or reference of one of its types.".
-type json_type() :: {module(), atom() | spectra:sp_type_reference()}.
-doc "Why `check_routes/1` refused a route's `json_type` configuration.".
-type problem() ::
    both_json_schema_and_json_type
    | {invalid_json_type, term()}
    | {unusable_json_type, json_type(), term()}
    | {invalid_max_body_length, term()}.
-doc "One decode error as it appears in the `400` response body.".
-type rendered() :: #{
    error_context := schema_violation | invalid_json,
    error_type := atom(),
    path := binary(),
    property => binary()
}.

-export_type([json_type/0, problem/0, rendered/0]).

-doc """
Validates the request body against `{Module, Type}` and puts the decoded term
on the request under `typed_body`.

A `json` key set by `nova_request_plugin` is reused, so the body is never
decoded twice. Without it the plugin reads the raw body itself, at most
`max_body_length` bytes: the route's `extra_state` value, else the plugin
option, else 1 000 000. `infinity` lifts the limit. A longer body is answered
with a `413` and not decoded.
""".
-spec pre_request(cowboy_req:req(), term(), map(), State) ->
    {ok, cowboy_req:req(), State} | {stop, cowboy_req:req(), State}.
pre_request(Req, {Mod, Type}, Options, State) when
    is_atom(Mod), is_atom(Type) orelse is_tuple(Type)
->
    case limit(Req, Options) of
        {ok, Max} ->
            typed(Req, Mod, Type, Max, Options, State);
        {error, Bad} ->
            ?LOG_ERROR(#{msg => ~"max_body_length must be a byte count or infinity", value => Bad}),
            {stop, cowboy_req:reply(500, Req), State}
    end;
pre_request(Req, JsonType, _Options, State) ->
    ?LOG_ERROR(#{msg => ~"json_type must be {Module, Type}", json_type => JsonType}),
    {stop, cowboy_req:reply(500, Req), State}.

typed(Req, Mod, Type, Max, Options, State) ->
    case body(Req, Max) of
        {json, Json, Req0} ->
            decode(Req0, Mod, Type, Json, [pre_decoded], Options, State);
        {raw, Body, Req0} ->
            decode(Req0, Mod, Type, Body, [], Options, State);
        {skip, Req0} ->
            {ok, Req0, State};
        unsupported ->
            Req0 = cowboy_req:reply(415, #{~"accept" => ~"application/json"}, Req),
            {stop, Req0, State};
        {too_large, Req0} ->
            ?LOG_WARNING(#{
                msg => ~"typed body refused", reason => ~"body too large", max_body_length => Max
            }),
            {stop, cowboy_req:reply(413, #{~"connection" => ~"close"}, Req0), State}
    end.

limit(#{extra_state := #{max_body_length := Max}}, _Options) -> valid(Max);
limit(_Req, #{max_body_length := Max}) -> valid(Max);
limit(_Req, _Options) -> {ok, ?MAX_BODY_LENGTH}.

valid(infinity) -> {ok, infinity};
valid(Max) when is_integer(Max), Max >= 0 -> {ok, Max};
valid(Bad) -> {error, Bad}.

over(_Size, infinity) -> false;
over(Size, Max) -> Size > Max.

-doc """
Checks every route of the running Nova applications and raises if one is
misconfigured.

Called from the plugin's `init/0`, after Nova has compiled the routes, so a
route with both `json_schema` and `json_type`, or a `json_type` spectra cannot
read, stops the application at boot instead of failing per request.
""".
-spec check_apps() -> ok.
check_apps() ->
    Env = nova:get_environment(),
    Apps = lists:usort([App || {App, _Prefix} <- nova_router:compiled_apps()]),
    Problems = lists:append([check_routes(routes(App, Env)) || App <- Apps]),
    case Problems of
        [] ->
            ok;
        _ ->
            ?LOG_ERROR(#{msg => ~"invalid nova_json_schemas routes", problems => Problems}),
            erlang:error({invalid_routes, Problems})
    end.

-doc """
Returns the problems found in the route groups of a router's `routes/1`.

Each problem is `{Path, Reason}`. An empty list means the routes are fine.
""".
-spec check_routes([map()]) -> [{term(), problem()}].
check_routes(Groups) ->
    [
        Problem
     || #{routes := Routes} <- Groups,
        is_list(Routes),
        Route <- Routes,
        Problem <- check_route(Route)
    ].

-doc """
Turns spectra errors into the JSON error body.

Each entry has `error_context`, `error_type` and `path`, a JSON Pointer
(RFC 6901) to the value that failed. spectra counts list positions from 1; the
pointer counts them from 0. A missing field is reported on its parent
object, with the field's name in `property`. The offending value is not echoed.
""".
-spec render([spectra:error()]) -> [rendered()].
render(Errors) ->
    [entry(E) || E <- Errors].

body(#{json := Json} = Req, Max) ->
    case over(byte_size(maps:get(body, Req, <<>>)), Max) of
        true -> {too_large, Req};
        false -> {json, Json, Req}
    end;
body(#{method := Method} = Req, Max) ->
    case cowboy_req:has_body(Req) of
        false ->
            case lists:member(Method, [~"GET", ~"HEAD", ~"DELETE", ~"OPTIONS"]) of
                true -> {skip, Req};
                false -> {raw, <<>>, Req}
            end;
        true ->
            case is_json(Req) of
                true -> read(Req, Max);
                false -> unsupported
            end
    end.

read(#{has_read_body := true} = Req, Max) ->
    Body = maps:get(body, Req, <<>>),
    case over(byte_size(Body), Max) of
        true -> {too_large, Req};
        false -> {raw, Body, Req}
    end;
read(Req, Max) ->
    case maps:get(body_length, Req, undefined) of
        Length when is_integer(Length) ->
            case over(Length, Max) of
                true -> {too_large, Req};
                false -> read(Req, Max, <<>>)
            end;
        _ ->
            read(Req, Max, <<>>)
    end.

read(Req, Max, Acc) ->
    Chunk =
        case Max of
            infinity -> ?CHUNK_LENGTH;
            _ -> min(?CHUNK_LENGTH, Max - byte_size(Acc) + 1)
        end,
    {Status, Data, Req0} = cowboy_req:read_body(Req, #{length => Chunk}),
    Body = <<Acc/binary, Data/binary>>,
    case {Status, over(byte_size(Body), Max)} of
        {_, true} -> {too_large, Req0};
        {ok, false} -> {raw, Body, Req0#{body => Body}};
        {more, false} -> read(Req0, Max, Body)
    end.

is_json(Req) ->
    try cowboy_req:parse_header(~"content-type", Req) of
        {~"application", ~"json", _} -> true;
        {~"application", Sub, _} -> is_suffixed(Sub);
        _ -> false
    catch
        _:_ -> false
    end.

is_suffixed(Sub) when byte_size(Sub) > 5 ->
    binary:part(Sub, byte_size(Sub), -5) =:= ~"+json";
is_suffixed(_) ->
    false.

decode(Req, Mod, Type, Data, Opts, Options, State) ->
    try spectra:decode(json, Mod, Type, Data, Opts) of
        {ok, Value} ->
            {ok, Req#{typed_body => Value}, State};
        {error, Errors} ->
            ?LOG_DEBUG(#{msg => ~"typed body rejected", json_type => {Mod, Type}, errors => Errors}),
            reject(Req, Errors, Options, State)
    catch
        Class:Reason ->
            ?LOG_ERROR(#{
                msg => ~"json_type could not be decoded",
                json_type => {Mod, Type},
                class => Class,
                reason => Reason
            }),
            {stop, cowboy_req:reply(500, Req), State}
    end.

reject(Req, Errors, #{render_errors := true}, State) ->
    Body = json:encode(render(Errors)),
    Req0 = cowboy_req:reply(400, #{~"content-type" => ~"application/json"}, Body, Req),
    {stop, Req0, State};
reject(Req, _Errors, _Options, State) ->
    {stop, cowboy_req:reply(400, Req), State}.

entry(#sp_error{type = decode_error}) ->
    #{error_context => invalid_json, error_type => decode_error, path => ~""};
entry(#sp_error{type = missing_data, location = Location}) when Location =/= [] ->
    [Name | Parent] = lists:reverse(Location),
    #{
        error_context => schema_violation,
        error_type => missing_data,
        path => pointer(lists:reverse(Parent)),
        property => segment(Name)
    };
entry(#sp_error{type = Type, location = Location}) ->
    #{error_context => schema_violation, error_type => Type, path => pointer(Location)}.

pointer(Location) ->
    pointer([escape(step(S)) || S <- Location], <<>>).

pointer([], Acc) ->
    Acc;
pointer([S | Rest], Acc) ->
    Next = <<Acc/binary, "/", S/binary>>,
    case byte_size(Next) > ?MAX_POINTER of
        true -> Acc;
        false -> pointer(Rest, Next)
    end.

step(N) when is_integer(N) -> integer_to_binary(N - 1);
step(S) -> segment(S).

segment(S) when is_atom(S) -> atom_to_binary(S);
segment(S) when is_integer(S) -> integer_to_binary(S);
segment(S) -> unicode:characters_to_binary(S).

escape(S) ->
    binary:replace(binary:replace(S, ~"~", ~"~0", [global]), ~"/", ~"~1", [global]).

routes(App, Env) ->
    try binary_to_existing_atom(<<(atom_to_binary(App))/binary, "_router">>) of
        Router ->
            _ = code:ensure_loaded(Router),
            case erlang:function_exported(Router, routes, 1) of
                true -> Router:routes(Env);
                false -> []
            end
    catch
        error:badarg -> []
    end.

check_route(Route) when is_tuple(Route), tuple_size(Route) >= 3 ->
    case element(tuple_size(Route), Route) of
        #{extra_state := Extra} when is_map(Extra) -> check_extra(element(1, Route), Extra);
        _ -> []
    end;
check_route(_) ->
    [].

check_extra(Path, #{json_schema := _, json_type := _}) ->
    [{Path, both_json_schema_and_json_type}];
check_extra(Path, #{json_type := _, max_body_length := Max} = Extra) ->
    case valid(Max) of
        {ok, _} -> check_extra(Path, maps:remove(max_body_length, Extra));
        {error, Bad} -> [{Path, {invalid_max_body_length, Bad}}]
    end;
check_extra(Path, #{json_type := {Mod, Type}}) when
    is_atom(Mod), is_atom(Type) orelse is_tuple(Type)
->
    probe(Path, {Mod, Type});
check_extra(Path, #{json_type := Other}) ->
    [{Path, {invalid_json_type, Other}}];
check_extra(_Path, _Extra) ->
    [].

probe(Path, {Mod, Type} = JsonType) ->
    try spectra:decode(json, Mod, Type, null, [pre_decoded]) of
        _ ->
            advise(Mod),
            []
    catch
        Class:Reason ->
            [{Path, {unusable_json_type, JsonType, {Class, Reason}}}]
    end.

advise(Mod) ->
    Baked = erlang:function_exported(Mod, '__spectra_type_info__', 0),
    case {Baked, application:get_env(spectra, module_types_cache, local)} of
        {false, local} ->
            ?LOG_WARNING(#{
                msg => ~"json_type module re-reads its types from the beam on every request",
                module => Mod,
                fix =>
                    ~"add -compile({parse_transform, spectra_transform}) to the module or set {spectra, [{module_types_cache, persistent}]}"
            });
        _ ->
            ok
    end.
