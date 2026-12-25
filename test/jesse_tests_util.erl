%%%=============================================================================
%% Copyright 2016- AUTHORS
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%
%%
%% @doc jesse test utility functions
%% @end
%%%=============================================================================

-module(jesse_tests_util).
%% -dialyzer({nowarn_function, ct:pal/1}).
%% -dialyzer({nowarn_function, ct:pal/2}).
%% -dialyzer({nowarn_function, test_server:lookup_config/2}).

%% API
-export([ get_tests/3
        , do_test/2
        , test_metaschema/1
        ]).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

%% JSON-Schema-Test-Suite attributes definitions
-define(DATA,        <<"data">>).
-define(DESCRIPTION, <<"description">>).
-define(OPTIONS,     <<"options">>).
-define(SCHEMA,      <<"schema">>).
-define(TESTS,       <<"tests">>).
-define(VALID,       <<"valid">>).

-ifdef(OTP_RELEASE). %% OTP 21+
-define(EXCEPTION(C, R, Stacktrace), C:R:Stacktrace ->).
-else.
-define( EXCEPTION(C, R, Stacktrace)
       , C:R -> Stacktrace = erlang:get_stacktrace(),
       ).
-endif.

%%% API

get_tests(RelativeTestsDir, DefaultSchema, Config) ->
  TestsDir = filename:join( ?config(data_dir, Config)
                          , RelativeTestsDir
                          ),
  TestFiles = filelib:wildcard(TestsDir ++ "/*.json"),
  lists:map( fun(TestFile) ->
                 {ok, Bin} = file:read_file(TestFile),
                 Tests = jsx:decode(Bin, [{return_maps, false}]),
                 Key = testfile_to_key(TestFile),
                 CaseConfig = {Tests, DefaultSchema},
                 {Key, CaseConfig}
             end
           , TestFiles
           ).

do_test(Key, Config) ->
  {Tests, DefaultSchema} = ?config(Key, Config),
  SkipList = ?config(skip_list, Config),
  lists:foreach(
    fun(Test) ->
        Description = get_path(?DESCRIPTION, Test),
        Schema = get_path(?SCHEMA, Test),
        SchemaTests = get_path(?TESTS, Test),
        Options = get_path(?OPTIONS, Test),
        ct:pal( "** Description: ~s~n"
                "** Options: ~p~n"
                "** Schema: ~p~n"
                "** Schema tests: ~p~n"
              , [Description, Options, Schema, SchemaTests]
              ),
        KeyBin = list_to_binary(Key),
        %% A skip-list entry may target a specific case ({File, Description})
        %% or, with the '_' wildcard, every case in a file ({File, '_'}).
        IsSkipped = lists:member({KeyBin, Description}, SkipList)
                    orelse lists:member({KeyBin, '_'}, SkipList),
        case IsSkipped of
          true ->
            ct:pal("In skip-list");
          false ->
            test_schema(DefaultSchema, Options, Schema, SchemaTests,
                        ?config(data_dir, Config))
        end
    end
   , Tests
   ).

test_metaschema(Config) ->
  {_, DefaultSchema} = ?config("ref", Config),
  DataDir = ?config(data_dir, Config),
  Loader = fun(URI) -> load_schema(URI, DefaultSchema, DataDir) end,
  Opts = [{default_schema_ver, DefaultSchema}, {schema_loader_fun, Loader}],
  Schema = [{<<"$ref">>, DefaultSchema}],
  Valid = [{<<"minLength">>, 1}],
  Invalid = [{<<"minLength">>, -1}],
  ?assertEqual({ok, Valid}, jesse:validate_with_schema(Schema, Valid, Opts)),
  ?assertMatch({error, [{data_invalid, _, _, _, _} | _]},
               jesse:validate_with_schema(Schema, Invalid, Opts)).

%%% Internal functions

test_schema(DefaultSchema, Opts0, Schema, SchemaTests, DataDir) ->
  Opts1 = make_options(Opts0),
  lists:foreach( fun(Test) ->
                     Description = get_path(?DESCRIPTION, Test),
                     Instance = get_path(?DATA, Test),
                     ct:pal("* Test case: ~s~n", [Description]),
                     Opts = [ {default_schema_ver, DefaultSchema}
                            , {schema_loader_fun,
                               fun(URI) ->
                                   load_schema(URI, DefaultSchema, DataDir)
                               end}
                            ] ++ Opts1,
                     try jesse:validate_with_schema(Schema, Instance, Opts) of
                         Result ->
                         ct:pal("Result: ~p~n", [Result]),
                         case get_path(?VALID, Test) of
                           true ->
                             ?assertEqual({ok, Instance}, Result);
                           false ->
                             ?assertMatch({error, _}, Result);
                           ExpectedErrors ->
                             {error, Errors} = Result,
                             GotErrors =
                               [atom_to_binary(E, utf8)
                                || {data_invalid, _, E, _, _} <- Errors],
                             (ExpectedErrors == GotErrors)
                               orelse error({unexpected_error, GotErrors})
                         end
                     catch ?EXCEPTION(C, R, Stacktrace)
                         ct:pal( "Error: ~p:~p~n"
                                 "Stacktrace: ~p~n"
                               , [C, R, Stacktrace]
                               ),
                         erlang:raise(C, R, Stacktrace)
                     end
                 end
               , SchemaTests
               ).

make_options(Options) ->
  lists:map( fun ({Key0, Value0}) ->
                 Key = case is_binary(Key0) of
                         true -> list_to_existing_atom(binary_to_list(Key0));
                         false -> Key0
                       end,
                 Value = case is_binary(Value0) of
                         true -> list_to_existing_atom(binary_to_list(Value0));
                         false -> Value0
                       end,
                 {Key, Value}
             end
           , Options
           ).

testfile_to_key(TestFile) ->
  filename:rootname(filename:basename(TestFile)).

get_path(Key, Schema) ->
  jesse_json_path:path(Key, Schema).

load_schema(URI, DefaultSchema, DataDir) ->
  case list_to_binary(URI ++ "#") =:= DefaultSchema of
    true ->
      {ok, Body} = file:read_file(filename:join(DataDir, "metaschema.json")),
      jsx:decode(Body, [{return_maps, false}]);
    false ->
      load_remote_schema(URI)
  end.

load_remote_schema(URI) ->
  %% reuse jesse's policy: verify TLS certs when a CA store is available
  %% (OTP 27+), configurable via the jesse ssl_opts application env var;
  %% see jesse_database:get_ssl_opts/0
  HttpOptions = [{ssl, jesse_database:get_ssl_opts()}],
  {ok, Response} = httpc:request( get
                                , {URI, []}
                                , HttpOptions
                                , [{body_format, binary}]),
  {{_Line, 200, _}, _Headers, Body} = Response,
  jsx:decode(Body, [{return_maps, false}]).
