# nova_json_schemas

Nova plugin for validating input data against JSON schema.

## Usage

First include `nova_json_schemas` in your `rebar.config` file:

```erlang

{deps, [
        {nova_json_schemas, "~> 0.3"}
	]}.
```

Update your router to make use of this plugin and to tell where JSON-schemas for each route will be located:

```erlang
routes(_Environment) ->
    [
      #{prefix => "",
        security => false,
	plugins => [
		   {pre_request, nova_json_schemas, #{render_errors => true}},
                   {pre_request, nova_request_plugin, #{decode_json_body => true}}
		   ],
	routes => [
	       {"/my_route", {my_controller, do_something}, #{extra_state => #{json_schema => "schemas/my_schema.json"}}}
	         ]
	}
    ].
```

**Note!** You need to invoke the `nova_request_plugin` with `decode_json_body` set to true _AFTER_ the `nova_json_schemas` in the list since Nova runs the plugins bottom-up.

Then put `my_schema.json` in the `priv/schemas/` directory of your main Nova application. At start the plugin loads every `.json` file under `priv/schemas/` and registers it under its path relative to `priv`, such as `schemas/my_schema.json`; use that path as `json_schema`. A path that was not loaded at start is read from `priv` on first use.

### Additional validation and other options to Jesse

The schema validation is performed by the Jesse library
(https://github.com/for-GET/jesse). To perform additional custom
validation, you can pass an `external_validator` option to Jesse via a
`jesse_options` entry in the `extra_state`. Other options to Jesse are
passed the same way:

``` erlang
  #{extra_state => #{json_schema => "...",
                     jesse_options => [{external_validator, ValidatorFun}]
                    }
   }
```

The validation function takes a value and a Jesse state and should return a
new state; see the Jesse documentation for details.


## Typed request bodies with spectra

Instead of a JSON schema file, a route can name an Erlang type with
`json_type => {Module, Type}`. The plugin decodes the body with
[spectra](https://hex.pm/packages/spectra) into the term that type describes
and puts it on the request as `typed_body`. The type is the schema: there is
no `.json` file to keep in step with the code.

```erlang
-module(user_api).
-compile({parse_transform, spectra_transform}).

-export([create/1]).
-export_type([new_user/0]).

-type role() :: admin | member.
-type new_user() :: #{
    name := binary(),
    age := 0..150,
    role := role(),
    score => number()
}.

create(#{typed_body := #{name := Name, role := Role}}) ->
    {json, 201, #{}, #{name => Name, role => Role}}.
```

```erlang
routes(_Environment) ->
    [
      #{prefix => "",
        security => false,
        plugins => [
                    {pre_request, nova_json_schemas, #{render_errors => true}}
                   ],
        routes => [
                   {"/users", {user_api, create},
                    #{methods => [post], extra_state => #{json_type => {user_api, new_user}}}}
                  ]
       }
    ].
```

`Type` is anything `spectra:decode/5` accepts: a type or record name
(`new_user`), `{type, Name, Arity}` or `{record, Name}`. Records decode to
records, `-type` maps to maps, and atoms (enums or `atom()`) are only decoded to
atoms that already exist, so a request cannot create atoms.

A route can carry `json_schema` or `json_type`, not both. The plugin checks
every route when it starts: a route with both keys, a `json_type` that is not
`{Module, Type}`, or a type spectra cannot load stops the application at boot
with an error that names the route.

### Reading the body

- If `nova_request_plugin` with `decode_json_body => true` ran before this
  plugin, the decoded `json` is reused and the body is not decoded again.
- Otherwise the plugin reads the raw body itself and decodes it once, so a
  route with only `json_type` does not need `nova_request_plugin`. The raw body
  is kept on the request as `body`.

If you use both plugins, the order is the same as for `json_schema` (see the
note above): `nova_request_plugin` has to run first, or it will find the body
already read.

### Body size limit

A typed body longer than `max_body_length` bytes is answered with `413` and
`connection: close`, and is not decoded. The default is `1000000` (1 MB), and
`infinity` lifts the limit. Set it on the plugin, or per route, where it wins:

```erlang
{pre_request, nova_json_schemas, #{render_errors => true, max_body_length => 64000}}

{"/uploads", {upload_api, create},
 #{methods => [post],
   extra_state => #{json_type => {upload_api, upload}, max_body_length => 5000000}}}
```

The plugin stops reading as soon as the body passes the limit, and refuses a
request whose `content-length` is already over it without reading. A body that
`nova_request_plugin` has already read is checked against the same limit. The
name matches the `max_body_length` option of `nova_request_plugin` in Nova
releases that limit request bodies. An invalid value on a route stops the
application at boot.

| Request | Answer |
| --- | --- |
| body matches the type | the controller runs, with `typed_body` set |
| body does not match the type | `400` |
| body is not valid JSON, or a POST, PUT or PATCH has no body | `400` |
| body with a content type other than `application/json` or `application/*+json` | `415` with `accept: application/json` |
| body longer than `max_body_length` | `413` with `connection: close` |
| GET, HEAD, DELETE or OPTIONS without a body | the controller runs, without `typed_body` |
| spectra cannot load the type at request time | `500` and an error log |

### Error body

With `render_errors => true` a `400` has a JSON array with one entry per error:

```json
[{"error_context": "schema_violation", "error_type": "type_mismatch", "path": "/age"}]
```

- `error_context` is `schema_violation`, or `invalid_json` when the body is not JSON.
- `error_type` is spectra's error type: `type_mismatch`, `missing_data`,
  `no_match` (no branch of a union matched), `not_matched_fields` or
  `decode_error`.
- `path` is a JSON Pointer (RFC 6901) to the failing value, cut at whole
  segments to 256 bytes. A missing field is reported on its parent object, with
  its name in `property`.
- The value that failed is not echoed back.

This is not the shape of `json_schema` routes, which keep their current entries
(`field_info`, `error_type`, `actual_value`, `expected_value`) so existing
clients do not break. Both modes share `error_context` and `error_type`, and
both answer `400` with no body when `render_errors` is not set.

spectra reports fields by their Erlang name. With `field_aliases` the `path`
and `property` show the Erlang name, not the JSON key.

### Performance

By default spectra reads a module's types from its `debug_info` on every call
(`module_types_cache` is `local`), which is about 50 times slower than a cached
lookup. Use one of:

- `-compile({parse_transform, spectra_transform}).` in each module that
  declares a `json_type`. It compiles the type information into the module, so
  it also works in releases that strip `debug_info` (relx `{mode, prod}`).
- `{spectra, [{module_types_cache, persistent}]}` in `sys.config`, if the
  release keeps `debug_info` and you do not hot-load new type definitions.

The plugin logs a warning at boot for each `json_type` module that has neither.

### Things to know about spectra

- Unknown keys in the body are ignored.
- `float()` rejects a JSON number without a fraction, such as `1`
  (andreashasse/spectra#211). JavaScript and Dart clients send `1.0` as `1`,
  so use `number()` for floats that clients send.
- spectra needs OTP 27 or later.

## Report bugs and/or contribute

If you find a bug or want to contribute either open a issue (Bug) or create a pull request :)
