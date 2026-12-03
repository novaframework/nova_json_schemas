-module(schema_app_controller).

-export([handle/1, bad_request/1]).

handle(_Req) ->
    {status, 200}.

bad_request(#{status_data := #{json_schema_errors := Errors}}) ->
    {json, 400, #{}, #{valid => false, errors => Errors}};
bad_request(_Req) ->
    {status, 400}.
