-module(template_compiler_basic_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("kernel/include/file.hrl").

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
        [hello_world_test
        ,hello_world2_test
        ,hello_world_block_test
        ,hello_world_block2_test
        ,hello_world_block3_test
        ,hello_world_comment_test
        ,block_nested_error_test
        ,block_nested_spaceless_error_test
        ,block_nested_javascript_error_test
        ,block_nested_filter_error_test
        ,touch_unchanged_template_test
        ,compile_binary_content_module_name_test
        ,block_render_test
        ,extends_args_test
        ,inherit_args_test
        ,overrules_args_test
        ,raw_test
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

hello_world_test(_Config) ->
    % io:format(user, "~p", [Config]),
    {ok, Bin} = template_compiler:render("hello_world.tpl", #{}, [], undefined),
    <<"Hello World!">> = iolist_to_binary(Bin),
    ok.

hello_world2_test(_Config) ->
    {ok, Bin} = template_compiler:render("hello_world2.tpl", #{}, [], undefined),
    <<"Hello World!">> = iolist_to_binary(Bin),
    ok.

hello_world_block_test(_Config) ->
    {ok, Bin} = template_compiler:render("hello_world_block.tpl", #{}, [], undefined),
    <<"Hello World!">> = iolist_to_binary(Bin),
    ok.

hello_world_block2_test(_Config) ->
    {ok, Bin} = template_compiler:render("hello_world_block2.tpl", #{}, [], undefined),
    <<"Bye World!">> = iolist_to_binary(Bin),
    ok.

hello_world_block3_test(_Config) ->
    {ok, Bin} = template_compiler:render("hello_world_block3.tpl", #{}, [], undefined),
    <<"Bye Hello World!">> = iolist_to_binary(Bin),
    ok.

hello_world_comment_test(_Config) ->
    {ok, Bin} = template_compiler:render("hello_world_comment.tpl", #{}, [], undefined),
    <<"Hello World!">> = iolist_to_binary(Bin),
    ok.

block_nested_error_test(_Config) ->
    {error, {duplicate_nested_block, <<"main">>}} = template_compiler:render("block_nested_error.tpl", #{}, [], undefined),
    ok.

block_nested_spaceless_error_test(_Config) ->
    {error, {duplicate_nested_block, <<"main">>}} =
        template_compiler:render("block_nested_spaceless.tpl", #{}, [], undefined),
    ok.

block_nested_javascript_error_test(_Config) ->
    {error, {duplicate_nested_block, <<"main">>}} =
        template_compiler:render("block_nested_javascript.tpl", #{}, [], undefined),
    ok.

block_nested_filter_error_test(_Config) ->
    {error, {duplicate_nested_block, <<"main">>}} =
        template_compiler:render("block_nested_filter.tpl", #{}, [], undefined),
    ok.

%% A checksum match must refresh the cache without replacing the loaded code.
touch_unchanged_template_test(Config) ->
    Filename = filename:join(?config(priv_dir, Config), "touch_unchanged.tpl"),
    Mtime1 = {{2000, 1, 1}, {12, 0, 0}},
    Mtime2 = {{2000, 1, 2}, {12, 0, 0}},
    ok = file:write_file(Filename, <<"Hello">>),
    try
        ok = file:write_file_info(Filename, #file_info{mtime=Mtime1}, [{time, universal}]),
        {ok, Module} = template_compiler:lookup(Filename, [], undefined),
        Timestamp = Module:timestamp(),
        Checksum = Module:content_checksum(),
        Mtime1 = Module:mtime(),
        Key = {template_compiler_runtime:get_context_name(undefined),
               template_compiler_runtime, Filename},
        [{tpl, Key, Module, Mtime1}] = ets:lookup(template_compiler_admin, Key),

        ok = file:write_file_info(Filename, #file_info{mtime=Mtime2}, [{time, universal}]),
        {ok, Module} = template_compiler:lookup(Filename, [], undefined),
        [{tpl, Key, Module, Mtime2}] = ets:lookup(template_compiler_admin, Key),
        Timestamp = Module:timestamp(),
        Checksum = Module:content_checksum(),
        Mtime1 = Module:mtime(),

        % The cached time now passes the next lookup's modification check.
        false = template_compiler_runtime:is_modified(Filename, Mtime2, undefined),
        {ok, Module} = template_compiler:lookup(Filename, [], undefined),
        Timestamp = Module:timestamp(),
        ok
    after
        template_compiler:flush_file(Filename),
        file:delete(Filename)
    end.

compile_binary_content_module_name_test(Config) ->
    Filename = filename:join([test_data_dir(Config), "stable_module_name.tpl"]),
    {ok, Mod1} = template_compiler:compile_binary(<<"Hello">>, Filename, [], undefined),
    Checksum1 = Mod1:content_checksum(),
    Timestamp1 = Mod1:timestamp(),
    {ok, Mod2} = template_compiler:compile_binary(<<"Hello">>, Filename, [], undefined),
    Mod1 = Mod2,
    Checksum1 = Mod2:content_checksum(),
    Timestamp1 = Mod2:timestamp(),
    {ok, Mod3} = template_compiler:compile_binary(<<"Bye">>, Filename, [], undefined),
    true = Mod1 =/= Mod3,
    <<"Hello">> = iolist_to_binary(Mod1:render(#{}, #{}, undefined)),
    <<"Bye">> = iolist_to_binary(Mod3:render(#{}, #{}, undefined)),
    {ok, Mod1} = template_compiler:compile_binary(<<"Hello">>, Filename, [], undefined),
    true = Checksum1 =/= Mod3:content_checksum(),
    ok.

block_render_test(_Config) ->
    {ok, BinA} = template_compiler:render_block(a, "block_render.tpl", #{}, [], undefined),
    <<"A">> = iolist_to_binary(BinA),
    {ok, BinB} = template_compiler:render_block(b, "block_render.tpl", #{}, [], undefined),
    <<"B">> = iolist_to_binary(BinB),
    ok.

extends_args_test(_Config) ->
    {ok, Bin} = template_compiler:render("extends_args_child.tpl", #{}, [], undefined),
    <<"Hello World">> = iolist_to_binary(Bin),
    ok.

inherit_args_test(_Config) ->
    {ok, Bin} = template_compiler:render("inherit_args_child.tpl", #{}, [], undefined),
    <<"Bye Hello World">> = iolist_to_binary(Bin),
    ok.

overrules_args_test(Config) ->
    Filename = filename:join([test_data_dir(Config), "overrules_args.tpl"]),
    {ok, Mod} = template_compiler:lookup(Filename, [], undefined),
    overrules = Mod:extends(),
    {overrules, Vars, undefined} = Mod:extends_runtime(#{}, undefined),
    <<"World">> = maps:get(who, Vars),
    ok.

raw_test(_Config) ->
    {ok, Bin} = template_compiler:render("raw.tpl", #{}, [], undefined),
    <<"Before This is {%%} raw  After">> = iolist_to_binary(Bin),
    ok.

test_data_dir(Config) ->
    filename:join([
        filename:dirname(filename:dirname(?config(data_dir, Config))),
        "test-data"]).
