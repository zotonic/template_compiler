-module(template_compiler_module_SUITE).

-include_lib("stdlib/include/assert.hrl").

-export([all/0, literal_values_test/1, block_literal_values_test/1]).

all() ->
    [literal_values_test, block_literal_values_test].

%% A timestamp with 909001 microseconds used to be reinterpreted by the
%% second Merl substitution pass, lifting it into a function clause. Supply
%% the same literal through the public AST input to avoid a clock-dependent test.
literal_values_test(_Config) ->
    lists:foreach(fun(Value) -> check_literal(Value, []) end, literal_values()).

block_literal_values_test(_Config) ->
    lists:foreach(fun(Value) ->
        check_literal(Value, [{test_block, erl_syntax:abstract(Value), false}])
    end, literal_values()).

literal_values() ->
    [{1796, 904360, N} || N <- [909001, 123456, 9091, 90901, 909019, 909099, 909999]]
        ++ ['@literal', "'@literal", <<"@literal">>].

check_literal(Value, Blocks) ->
    Module = template_compiler_literal_test,
    Before = os:timestamp(),
    Forms = template_compiler_module:compile(
        Module, <<"literal_test.tpl">>, {{2026, 12, 10}, {13, 39, 20}},
        <<>>, false, template_compiler_runtime,
        {undefined, erl_syntax:abstract(undefined)}, [], Blocks,
        {erl_syntax:abstract(Value), [], #{}, false}),
    After = os:timestamp(),
    Reverted = [erl_syntax:revert(Form) || Form <- Forms],
    {ok, Module, Binary, _Warnings} = compile:forms(Reverted, [return]),
    {module, Module} = code:load_binary(Module, "literal_test.tpl", Binary),
    try
        ?assertEqual(Value, Module:render(#{}, #{}, undefined)),
        ?assertEqual(<<>>, Module:render_block(missing, #{}, #{}, undefined)),
        case Blocks of
            [] -> ?assertEqual([], Module:blocks());
            [_] ->
                ?assertEqual([test_block], Module:blocks()),
                ?assertEqual(Value, Module:render_block(test_block, #{}, #{}, undefined))
        end,
        ?assert(Module:timestamp() >= Before),
        ?assert(Module:timestamp() =< After)
    after
        code:delete(Module),
        code:purge(Module)
    end.
