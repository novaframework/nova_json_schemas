-module(typed_body_plain).

-export_type([point/0]).

-record(point, {x :: integer(), y :: integer()}).
-type point() :: #point{}.
