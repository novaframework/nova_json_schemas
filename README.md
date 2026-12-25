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


## Report bugs and/or contribute

If you find a bug or want to contribute either open a issue (Bug) or create a pull request :)
