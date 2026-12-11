-module(template_compiler_include_SUITE).

-include_lib("common_test/include/ct.hrl").

-include("../include/template_compiler.hrl").

-compile(export_all).


suite() ->
    [
        {timetrap, {seconds, 30}}
    ].

all() ->
    [
        {group, basic}
    ].

groups() ->
    [{basic, [],
        [include_test
        ,include_dynamic_test
        ,include_args_test
        ,catinclude_literal_id_test
        ,catinclude_literal_argument_test
        ,merl_literals_test
        ,context_vars_codegen_test
        ,include_undefined_test
        ,compose_test
        ,compose_inherit_test
        ,debug_points_metadata_test
        ,debug_points_runtime_test
        ,debug_points_compile_selection_test
        ,flush_debug_test
        ,flush_debug_context_name_test
        ]}].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(template_compiler),
    application:set_env(template_compiler, template_dir, test_data_dir(Config)),
    Config.

end_per_suite(_Config) ->
    ok.

init_per_group(basic, Config) ->
    Config.

end_per_group(basic, _Config) ->
    ok.

include_test(_Config) ->
    % io:format(user, "~p", [Config]),
    {ok, Bin1} = template_compiler:render("include.tpl", #{}, [], undefined),
    <<"abc">> = iolist_to_binary(Bin1),

    {ok, #template_file{ filename = Filename }} = template_compiler_runtime:map_template(<<"include.tpl">>, [], undefined),
    {ok, Mod} = template_compiler:lookup(Filename, [], undefined),
    [ #{
        template := <<"include_b.tpl">>,
        line := 1,
        column := _,
        is_catinclude := false,
        method := normal
      } ] = Mod:includes(),

    ok.

%% Exercise the public template path: Merl-like integers must remain literal
%% both as category IDs and as named arguments passed to the included template.
catinclude_literal_id_test(_Config) ->
    lists:foreach(fun(N) ->
        catinclude_literal(N, 17)
    end, [909001, 90901, 909019, 909099, 909999, 9091]).

catinclude_literal_argument_test(_Config) ->
    lists:foreach(fun(N) ->
        catinclude_literal(1, N)
    end, [909001, 90901, 909019, 909099, 909999, 9091]).

%% Exercise nested substitutions through the public compiler, including
%% block closures and debug wrappers. Merl markers are ordinary template data.
merl_literals_test(_Config) ->
    Literals = [
        <<"9090">>, <<"9091">>, <<"90900">>, <<"90901">>, <<"90919">>,
        <<"90991">>, <<"909001">>, <<"9090091">>, <<"909019">>, <<"909999">>,
        <<"`@literal`">>, <<"`@runtime`">>, <<"`@@literal`">>,
        <<"`@_literal`">>, <<"`@_@literal`">>
    ],
    lists:foreach(fun(Literal) ->
        Value = ["{{ ", Literal, " }}"],
        Expected = binary:replace(Literal, <<"`">>, <<>>, [global]),
        Cases = [
            {Value, Expected},
            {["{% with %{ value: ", Literal, " } as data %}",
                "{% for v in [data.value] %}{{ v|default:", Literal, " }}",
                "{% endfor %}{% endwith %}"], Expected},
            {["{% catinclude \"catinclude_literal.tpl\" ", Literal,
                " n=", Literal, " %}"], [Expected, ":", Expected]},
            {["{% compose \"compose_b.tpl\" v=", Literal, " %}",
                "{% block a %}{{ v }}", Value, "{% endblock %}{% endcompose %}"],
                ["x", Expected, Expected, "y"]},
            {["{% catcompose \"compose_b.tpl\" ", Literal, " v=", Literal, " %}",
                "{% block a %}{{ v }}", Value, "{% endblock %}{% endcompose %}"],
                ["x", Expected, Expected, "y"]},
            {["{% fragment panel %}{% block title %}base{% endblock %}{{ _body }}",
                "{% endfragment %}{% useblock panel %}{% block title %}",
                Value, "{% endblock %}", Value, "{% enduseblock %}"],
                [Expected, Expected]}
        ],
        lists:foreach(fun({Template, Result}) ->
            lists:foreach(fun(Options) ->
                {ok, Module} = template_compiler:compile_binary(
                    iolist_to_binary(Template), <<"merl_literals.tpl">>, Options, undefined),
                Blocks = template_compiler_runtime_internal:merge_blocks(
                    Module:blocks(), Module, Module, fun Module:render_block/4, #{}),
                ExpectedResult = iolist_to_binary(Result),
                ExpectedResult = iolist_to_binary(Module:render(#{}, Blocks, undefined))
            end, [[], [{debug_points, all}]])
        end, Cases)
    end, Literals).

context_vars_codegen_test(_Config) ->
    Options = [{context_vars, [<<"language">>]}],
    lists:foreach(fun(Tag) ->
        Template = iolist_to_binary(["{% ", Tag, " 909001 language=`@literal` %}"]),
        {ok, Module} = template_compiler:compile_binary(
            Template, <<"context_vars_tag.tpl">>, Options, undefined),
        <<>> = iolist_to_binary(Module:render(#{}, #{}, undefined))
    end, ["image", "image_url", "image_data_url", "media"]),
    {ok, IfModule} = template_compiler:compile_binary(
        <<"{% if 909001 as language %}{{ language }}{% endif %}">>,
        <<"context_vars_if.tpl">>, Options, undefined),
    <<"909001">> = iolist_to_binary(IfModule:render(#{}, #{}, undefined)).

catinclude_literal(Id, N) ->
    Template = iolist_to_binary([
        "{% catinclude \"catinclude_literal.tpl\" ", integer_to_binary(Id),
        " n=", integer_to_binary(N), " %}"
    ]),
    {ok, Module} = template_compiler:compile_binary(
        Template, <<"catinclude_literal_parent.tpl">>, [], undefined),
    Expected = iolist_to_binary([integer_to_binary(Id), ":", integer_to_binary(N)]),
    Expected = iolist_to_binary(Module:render(#{}, #{}, undefined)),
    ok.

include_dynamic_test(_Config) ->
    {ok, Bin1} = template_compiler:render("include_dynamic.tpl", #{ t => "include_b.tpl" }, [], undefined),
    <<"abc">> = iolist_to_binary(Bin1),

    {ok, Bin2} = template_compiler:render("include_dynamic.tpl", #{ t => "include_b_no_trailing_newline.tpl" }, [], undefined),
    <<"abc">> = iolist_to_binary(Bin2),

    {ok, Bin3} = template_compiler:render("include_dynamic.tpl", #{ t => "include_b_trailing_dos_newline.tpl" }, [], undefined),
    <<"abc">> = iolist_to_binary(Bin3),

    ok.

include_args_test(_Config) ->
    {ok, Bin1} = template_compiler:render("include_args.tpl", #{ a => 1, b => 2 }, [], undefined),
    <<"a3:2:truec">> = iolist_to_binary(Bin1),
    ok.

include_undefined_test(_Config) ->
    {ok, Bin1} = template_compiler:render("include_undefined.tpl", #{ template => undefined }, [], undefined),
    <<"ac">> = iolist_to_binary(Bin1),
    ok.

compose_test(_Config) ->
    {ok, Bin1} = template_compiler:render("compose.tpl", #{}, [], undefined),
    <<"AxB1yC">> = iolist_to_binary(Bin1),
    ok.

compose_inherit_test(_Config) ->
    {ok, Bin1} = template_compiler:render("compose2.tpl", #{}, [], undefined),
    <<"AxBXYC1yD">> = iolist_to_binary(Bin1),
    ok.

debug_points_metadata_test(_Config) ->
    {ok, #template_file{ filename = Filename }} = template_compiler_runtime:map_template(<<"debug_value.tpl">>, [], undefined),
    {ok, Mod1} = template_compiler:lookup(Filename, [], undefined),
    false = Mod1:is_debug_compiled(),
    [{_, Line, Column}|_] = Mod1:debug_points(),
    EnabledPoint = {Line, Column},

    {ok, Mod2} = template_compiler:compile_file(Filename, [{debug_points, [EnabledPoint]}], undefined),
    false = (Mod1 =:= Mod2),
    true = Mod2:is_debug_compiled(),
    true = (Mod1:debug_points() =:= Mod2:debug_points()),
    #{ EnabledPoint := true } = Mod2:enabled_debug_points(),
    ok.

debug_points_runtime_test(_Config) ->
    Context = #{ trace_pid => self() },
    {ok, #template_file{ filename = Filename }} = template_compiler_runtime:map_template(<<"debug_value.tpl">>, [], undefined),
    {ok, Mod0} = template_compiler:lookup(Filename, [], Context),
    [Point = {_, Line, Column}|_] = Mod0:debug_points(),
    EnabledPoint = {Line, Column},
    CompileOptions = [
        {runtime, template_compiler_debug_runtime},
        {debug_points, [EnabledPoint]}
    ],
    RenderOptions = [
        {runtime, template_compiler_debug_runtime}
    ],
    {ok, Mod} = template_compiler:compile_file(Filename, CompileOptions, Context),
    [Point|_] = Mod:debug_points(),

    {ok, Bin1} = template_compiler:render("debug_value.tpl", #{ a => 1 }, RenderOptions, Context),
    <<"1">> = iolist_to_binary(Bin1),
    receive
        {trace_debug, _, Vars1} ->
            false = maps:is_key(debug_vars, Vars1)
    after 50 ->
        ok
    end,

    {ok, Bin2} = template_compiler:render("debug_value.tpl", #{ a => 2 }, RenderOptions, Context),
    <<"2">> = iolist_to_binary(Bin2),
    {TracePos, DebugVars} = receive_debug_trace(Filename, 1000),
    2 = maps:get(a, DebugVars),
    false = maps:is_key('$template', DebugVars),
    false = maps:is_key('$line', DebugVars),
    false = maps:is_key('$column', DebugVars),
    Point = TracePos,
    ok.

debug_points_compile_selection_test(_Config) ->
    {ok, #template_file{ filename = Filename }} = template_compiler_runtime:map_template(<<"debug_values.tpl">>, [], undefined),
    {ok, Mod0} = template_compiler:lookup(Filename, [], undefined),
    false = Mod0:is_debug_compiled(),
    [{_, Line1, Column1}, {_, Line2, Column2}] = Mod0:debug_points(),
    Point1 = {Line1, Column1},
    Point2 = {Line2, Column2},

    {ok, Mod1} = template_compiler:compile_file(Filename, [{debug_points, [Point1]}], undefined),
    true = Mod1:is_debug_compiled(),
    #{ Point1 := true } = Mod1:enabled_debug_points(),

    {ok, Mod2} = template_compiler:compile_file(Filename, [{debug_points, [Point2]}], undefined),
    false = (Mod1 =:= Mod2),
    #{ Point2 := true } = Mod2:enabled_debug_points(),
    #{ Point1 := true } = Mod1:enabled_debug_points(),
    ok.

flush_debug_test(_Config) ->
    {ok, #template_file{ filename = Filename }} = template_compiler_runtime:map_template(<<"debug_value.tpl">>, [], undefined),
    {ok, Mod0} = template_compiler:lookup(Filename, [], undefined),
    [{_, Line, Column}|_] = Mod0:debug_points(),
    {ok, Mod1} = template_compiler:compile_file(Filename, [{debug_points, [{Line, Column}]}], undefined),
    true = Mod1:is_debug_compiled(),
    ok = template_compiler:flush_debug(),
    {ok, Mod2} = template_compiler:lookup(Filename, [], undefined),
    false = Mod2:is_debug_compiled(),
    false = (Mod1 =:= Mod2),
    ok.

flush_debug_context_name_test(_Config) ->
    ContextA = #{ context_name => ctx_a },
    ContextB = #{ context_name => ctx_b },
    {ok, #template_file{ filename = FilenameA }} = template_compiler_runtime:map_template(<<"debug_value.tpl">>, [], undefined),
    {ok, #template_file{ filename = FilenameB }} = template_compiler_runtime:map_template(<<"debug_values.tpl">>, [], undefined),
    {ok, ModA0} = template_compiler:lookup(FilenameA, [], ContextA),
    {ok, ModB0} = template_compiler:lookup(FilenameB, [], ContextB),
    [{_, LineA, ColumnA}|_] = ModA0:debug_points(),
    [{_, LineB, ColumnB}|_] = ModB0:debug_points(),
    {ok, ModA1} = template_compiler:compile_file(FilenameA, [{debug_points, [{LineA, ColumnA}]}], ContextA),
    {ok, ModB1} = template_compiler:compile_file(FilenameB, [{debug_points, [{LineB, ColumnB}]}], ContextB),
    true = ModA1:is_debug_compiled(),
    true = ModB1:is_debug_compiled(),
    ok = template_compiler:flush_debug(ctx_a),
    {ok, ModA2} = template_compiler:lookup(FilenameA, [], ContextA),
    {ok, ModB2} = template_compiler:lookup(FilenameB, [], ContextB),
    false = ModA2:is_debug_compiled(),
    true = ModB2:is_debug_compiled(),
    false = (ModA1 =:= ModA2),
    true = (ModA0 =:= ModA2),
    true = ModA1:is_debug_compiled(),
    true = (ModB1 =:= ModB2),
    ok.

receive_debug_trace(Filename, Timeout) ->
    receive
        {trace_debug, {Filename, _, _} = SrcPos, Vars} ->
            {SrcPos, Vars}
    after Timeout ->
        ct:fail(no_debug_checkpoint)
    end.

test_data_dir(Config) ->
    filename:join([
        filename:dirname(filename:dirname(?config(data_dir, Config))),
        "test-data"]).
