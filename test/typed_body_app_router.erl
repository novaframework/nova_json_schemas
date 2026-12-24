-module(typed_body_app_router).

-export([routes/1]).

routes(_Env) ->
    persistent_term:get(typed_body_routes).
