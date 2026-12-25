-module(nova_json_schemas_tests).

-include_lib("eunit/include/eunit.hrl").

version_test() ->
    _ = application:load(nova_json_schemas),
    {ok, Vsn} = application:get_key(nova_json_schemas, vsn),
    #{version := Version} = nova_json_schemas:plugin_info(),
    ?assertEqual(list_to_binary(Vsn), Version).
