-module(typed_body_types).
-compile({parse_transform, spectra_transform}).

-export_type([new_user/0, role/0, labels/0]).

-type role() :: admin | member.
-type new_user() :: #{
    name := binary(),
    age := 0..150,
    role := role(),
    kind => atom(),
    tags => [binary()]
}.
-type labels() :: #{binary() => binary()}.
