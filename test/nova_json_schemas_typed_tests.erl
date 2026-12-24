-module(nova_json_schemas_typed_tests).

-include_lib("eunit/include/eunit.hrl").

-define(USER, {typed_body_types, new_user}).
-define(RENDER, #{render_errors => true}).

valid_test() ->
    Body = ~"{\"name\":\"Ada\",\"age\":36,\"role\":\"admin\",\"tags\":[\"x\"],\"extra\":1}",
    {ok, Req, st} = run(post(Body), ?USER, #{}),
    ?assertEqual(
        #{name => ~"Ada", age => 36, role => admin, tags => [~"x"]},
        maps:get(typed_body, Req)
    ),
    ?assertEqual(Body, maps:get(body, Req)).

record_without_transform_test() ->
    {ok, Req, st} = run(post(~"{\"x\":1,\"y\":2}"), {typed_body_plain, point}, #{}),
    ?assertEqual({point, 1, 2}, maps:get(typed_body, Req)).

out_of_range_test() ->
    Body = ~"{\"name\":\"Ada\",\"age\":151,\"role\":\"admin\"}",
    ?assertEqual(
        {400, [
            #{
                ~"error_context" => ~"schema_violation",
                ~"error_type" => ~"type_mismatch",
                ~"path" => ~"/age"
            }
        ]},
        rejected(post(Body), ?USER, ?RENDER)
    ).

wrong_type_test() ->
    Body = ~"{\"name\":7,\"age\":1,\"role\":\"admin\"}",
    ?assertMatch(
        {400, [#{~"error_type" := ~"type_mismatch", ~"path" := ~"/name"}]},
        rejected(post(Body), ?USER, ?RENDER)
    ).

nested_path_test() ->
    Body = ~"{\"name\":\"Ada\",\"age\":1,\"role\":\"admin\",\"tags\":[\"a\",2]}",
    ?assertMatch({400, [#{~"path" := ~"/tags/1"}]}, rejected(post(Body), ?USER, ?RENDER)).

missing_key_test() ->
    Body = ~"{\"name\":\"Ada\",\"role\":\"admin\"}",
    ?assertEqual(
        {400, [
            #{
                ~"error_context" => ~"schema_violation",
                ~"error_type" => ~"missing_data",
                ~"path" => ~"",
                ~"property" => ~"age"
            }
        ]},
        rejected(post(Body), ?USER, ?RENDER)
    ).

enum_test() ->
    Body = ~"{\"name\":\"Ada\",\"age\":1,\"role\":\"owner\"}",
    ?assertMatch(
        {400, [#{~"error_type" := ~"type_mismatch", ~"path" := ~"/role"}]},
        rejected(post(Body), ?USER, ?RENDER)
    ).

unknown_atom_not_created_test() ->
    Name = ~"zz_typed_body_never_an_atom",
    Enum = <<"{\"name\":\"Ada\",\"age\":1,\"role\":\"", Name/binary, "\"}">>,
    Kind = <<"{\"name\":\"Ada\",\"age\":1,\"role\":\"admin\",\"kind\":\"", Name/binary, "\"}">>,
    ?assertMatch({400, [#{~"path" := ~"/role"}]}, rejected(post(Enum), ?USER, ?RENDER)),
    ?assertMatch({400, [#{~"path" := ~"/kind"}]}, rejected(post(Kind), ?USER, ?RENDER)),
    ?assertError(badarg, binary_to_existing_atom(Name)).

invalid_json_test() ->
    ?assertEqual(
        {400, [
            #{~"error_context" => ~"invalid_json", ~"error_type" => ~"decode_error", ~"path" => ~""}
        ]},
        rejected(post(~"{\"name\":"), ?USER, ?RENDER)
    ).

no_render_errors_test() ->
    ?assertEqual({400, <<>>}, reply(run(post(~"{}"), ?USER, #{}))).

pre_decoded_json_test() ->
    Req = (req(~"POST", #{}, ~""))#{
        json => #{~"name" => ~"Ada", ~"age" => 3, ~"role" => ~"member"}
    },
    {ok, Req0, st} = run(Req, ?USER, #{}),
    ?assertEqual(#{name => ~"Ada", age => 3, role => member}, maps:get(typed_body, Req0)).

body_already_read_test() ->
    Req = (req(~"POST", json_headers(), ~""))#{
        has_body => true, has_read_body => true, body => ~"{\"x\":1,\"y\":2}"
    },
    {ok, Req0, st} = run(Req, {typed_body_plain, point}, #{}),
    ?assertEqual({point, 1, 2}, maps:get(typed_body, Req0)).

structured_json_type_test() ->
    Headers = #{~"content-type" => ~"application/vnd.api+json; charset=utf-8"},
    {ok, Req, st} = run(
        req(~"PATCH", Headers, ~"{\"x\":1,\"y\":2}"), {typed_body_plain, point}, #{}
    ),
    ?assertEqual({point, 1, 2}, maps:get(typed_body, Req)).

not_json_is_415_test() ->
    [
        ?assertMatch(
            {415, _}, reply(run(req(~"POST", #{~"content-type" => CT}, ~"{}"), ?USER, #{}))
        )
     || CT <- [~"text/plain", ~"application/x-www-form-urlencoded", ~"application/json-seq"]
    ],
    ?assertMatch({415, _}, reply(run(req(~"POST", #{}, ~"{}"), ?USER, #{}))).

get_without_body_skips_test() ->
    {ok, Req, st} = run(req(~"GET", #{}, ~""), ?USER, #{}),
    ?assertNot(maps:is_key(typed_body, Req)).

post_without_body_is_400_test() ->
    ?assertMatch(
        {400, [#{~"error_type" := ~"decode_error"}]},
        rejected(req(~"POST", #{}, ~""), ?USER, ?RENDER)
    ).

broken_json_type_is_500_test() ->
    ?assertMatch({500, _}, reply(run(post(~"{}"), {typed_body_types, no_such_type}, #{}))).

both_keys_at_request_is_500_test() ->
    Req = (post(~"{}"))#{extra_state => #{json_type => ?USER, json_schema => "schemas/x.json"}},
    ?assertMatch({500, _}, reply(call(Req, #{}))).

file_mode_unchanged_test() ->
    Schema = #{
        ~"type" => ~"object",
        ~"properties" => #{~"name" => #{~"type" => ~"string"}},
        ~"required" => [~"name"]
    },
    ok = jesse:add_schema("schemas/typed_body_test.json", Schema),
    Extra = #{extra_state => #{json_schema => "schemas/typed_body_test.json"}},
    Ok = maps:merge(post(~""), Extra#{json => #{~"name" => ~"Ada"}}),
    ?assertMatch({ok, _, st}, call(Ok, ?RENDER)),
    Bad = maps:merge(post(~""), Extra#{json => #{~"name" => 1}}),
    {400, Body} = reply(call(Bad, ?RENDER)),
    ?assertMatch(
        [
            #{
                ~"error_context" := ~"schema_violation",
                ~"error_type" := ~"wrong_type",
                ~"actual_value" := 1,
                ~"expected_value" := [~"name"],
                ~"field_info" := #{~"type" := ~"string"}
            }
        ],
        json:decode(Body)
    ).

check_routes_test() ->
    Routes = [
        #{
            prefix => "",
            routes => [
                {"/ok", {c, f}, #{extra_state => #{json_type => ?USER}}},
                {"/file", {c, f}, #{extra_state => #{json_schema => "schemas/x.json"}}},
                {"/both", {c, f}, #{extra_state => #{json_type => ?USER, json_schema => "x.json"}}},
                {"/bad", {c, f}, #{extra_state => #{json_type => new_user}}},
                {"/nomod", {c, f}, #{extra_state => #{json_type => {zz_no_such_module, t}}}},
                {"/notype", {c, f}, #{extra_state => #{json_type => {typed_body_types, nope}}}},
                {"/cap", {c, f}, #{extra_state => #{json_type => ?USER, max_body_length => big}}},
                {"/capok", {c, f}, #{extra_state => #{json_type => ?USER, max_body_length => 10}}},
                {"/plain", {c, f}},
                {404, {c, f}, #{}}
            ]
        }
    ],
    ?assertMatch(
        [
            {"/both", both_json_schema_and_json_type},
            {"/bad", {invalid_json_type, new_user}},
            {"/nomod", {unusable_json_type, {zz_no_such_module, t}, _}},
            {"/notype", {unusable_json_type, {typed_body_types, nope}, _}},
            {"/cap", {invalid_max_body_length, big}}
        ],
        nova_json_schemas_typed:check_routes(Routes)
    ).

over_route_cap_is_413_test() ->
    Req = (post(binary:copy(~"x", 50)))#{
        extra_state => #{json_type => ?USER, max_body_length => 10}
    },
    ?assertMatch({413, <<>>}, reply(call(Req, ?RENDER))).

over_plugin_cap_is_413_test() ->
    ?assertMatch(
        {413, _},
        reply(run(post(~"{\"x\":1,\"y\":2}"), {typed_body_plain, point}, #{max_body_length => 5}))
    ).

route_cap_overrides_plugin_cap_test() ->
    Req = (post(~"{\"x\":1,\"y\":2}"))#{
        extra_state => #{json_type => {typed_body_plain, point}, max_body_length => infinity}
    },
    ?assertMatch({ok, #{typed_body := {point, 1, 2}}, st}, call(Req, #{max_body_length => 5})).

known_length_over_default_cap_is_413_test() ->
    Req = (post(~"{\"x\":1,\"y\":2}"))#{body_length => 1000001},
    ?assertMatch({413, _}, reply(run(Req, {typed_body_plain, point}, #{}))).

body_read_in_chunks_test() ->
    Pad = binary:copy(~"a", 70000),
    Body = <<"{\"x\":1,\"y\":2,\"pad\":\"", Pad/binary, "\"}">>,
    {ok, Req, st} = run(post(Body), {typed_body_plain, point}, #{}),
    ?assertEqual({point, 1, 2}, maps:get(typed_body, Req)),
    ?assertEqual(Body, maps:get(body, Req)).

body_at_the_cap_is_read_test() ->
    Body = ~"{\"x\":1,\"y\":2}",
    Opts = #{max_body_length => byte_size(Body)},
    ?assertMatch(
        {ok, #{typed_body := {point, 1, 2}}, st}, run(post(Body), {typed_body_plain, point}, Opts)
    ).

already_read_body_over_cap_is_413_test() ->
    Body = ~"{\"x\":1,\"y\":2}",
    Decoded = (req(~"POST", json_headers(), ~""))#{json => #{~"x" => 1, ~"y" => 2}, body => Body},
    Raw = (req(~"POST", json_headers(), ~""))#{
        has_body => true, has_read_body => true, body => Body
    },
    [
        ?assertMatch({413, _}, reply(run(R, {typed_body_plain, point}, #{max_body_length => 3})))
     || R <- [Decoded, Raw]
    ].

invalid_cap_is_500_test() ->
    ?assertMatch({500, _}, reply(run(post(~"{}"), ?USER, #{max_body_length => -1}))).

pointer_escape_test() ->
    Errors = [
        {sp_error, ["a/b", "c~d", 1], type_mismatch, #{}},
        {sp_error, [lists:duplicate(200, $k), lists:duplicate(200, $k)], type_mismatch, #{}}
    ],
    ?assertMatch(
        [#{path := ~"/a~1b/c~0d/0"}, #{path := <<"/", _:200/binary>>}],
        nova_json_schemas_typed:render(Errors)
    ).

run(Req, JsonType, Options) ->
    call(Req#{extra_state => #{json_type => JsonType}}, Options).

call(Req, Options) ->
    Test = self(),
    Body = maps:get(test_body, Req),
    Conn = spawn_link(fun() -> conn(Test, Body) end),
    Result = nova_json_schemas:pre_request(Req#{pid => Conn}, #{}, Options, st),
    Conn ! stop,
    Result.

rejected(Req, JsonType, Options) ->
    case reply(run(Req, JsonType, Options)) of
        {Status, <<>>} -> {Status, <<>>};
        {Status, Body} -> {Status, json:decode(Body)}
    end.

reply({stop, #{pid := Conn}, st}) ->
    receive
        {Conn, {response, Status, _Headers, Body}} -> {Status, iolist_to_binary(Body)}
    after 1000 -> error(no_reply)
    end.

conn(Test, Body) ->
    receive
        {{_, _}, {read_body, From, Ref, Length, _}} when byte_size(Body) > Length ->
            <<Chunk:Length/binary, Rest/binary>> = Body,
            From ! {request_body, Ref, nofin, Chunk},
            conn(Test, Rest);
        {{_, _}, {read_body, From, Ref, _, _}} ->
            From ! {request_body, Ref, fin, byte_size(Body), Body},
            conn(Test, Body);
        {{_, _}, {response, _, _, _} = Response} ->
            Test ! {self(), Response},
            conn(Test, Body);
        stop ->
            ok
    end.

post(Body) ->
    req(~"POST", json_headers(), Body).

json_headers() ->
    #{~"content-type" => ~"application/json"}.

req(Method, Headers, Body) ->
    #{
        method => Method,
        headers => Headers,
        has_body => Body =/= <<>>,
        streamid => 1,
        test_body => Body,
        path => ~"/users"
    }.

check_apps_test_() ->
    {setup, fun() -> persistent_term:put(nova_apps, [{typed_body_app, "/"}]) end,
        fun(_) ->
            persistent_term:erase(nova_apps),
            persistent_term:erase(typed_body_routes)
        end,
        [
            ?_test(begin
                route(#{json_type => ?USER}),
                ?assertEqual(ok, nova_json_schemas_typed:check_apps())
            end),
            ?_test(begin
                route(#{json_type => ?USER, json_schema => "x.json"}),
                ?assertError(
                    {invalid_routes, [{"/u", both_json_schema_and_json_type}]},
                    nova_json_schemas_typed:check_apps()
                )
            end)
        ]}.

route(Extra) ->
    persistent_term:put(typed_body_routes, [#{routes => [{"/u", {c, f}, #{extra_state => Extra}}]}]).

malformed_json_type_is_500_test() ->
    ?assertMatch({500, _}, reply(run(post(~"{}"), new_user, #{}))).

map_key_path_test() ->
    ?assertMatch(
        {400, [#{~"path" := ~"/a~1b"}]},
        rejected(post(~"{\"ok\":\"x\",\"a/b\":1}"), {typed_body_types, labels}, ?RENDER)
    ).
