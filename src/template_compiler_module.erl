%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2016-2026 Marc Worrell
%% @doc Build the template module from the parts.
%% @end

%% Copyright 2016-2026 Marc Worrell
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

-module(template_compiler_module).
-author('Marc Worrell <marc@worrell.nl>').

-export([
    compile/10
    ]).

-include_lib("syntax_tools/include/merl.hrl").

compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, undefined) ->
    compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, erl_syntax:abstract(<<>>), [], #{}, false);
compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, {undefined, DebugPoints, EnabledDebugPoints, IsDebugCompiled}) ->
    compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, erl_syntax:abstract(<<>>), DebugPoints, EnabledDebugPoints, IsDebugCompiled);
compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, {TemplateAst, DebugPoints, EnabledDebugPoints, IsDebugCompiled}) ->
    compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, TemplateAst, DebugPoints, EnabledDebugPoints, IsDebugCompiled);
compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, TemplateAst) ->
    compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, TemplateAst, [], #{}, false).

compile(Module, Filename, Mtime, ContentChecksum, IsAutoid, Runtime, {Extends, ExtendsRuntimeAst}, Includes, BlockAsts, TemplateAst, DebugPoints, EnabledDebugPoints, IsDebugCompiled) ->
    Now = os:timestamp(),
    BlockNames = [ BN || {BN, _Tree, _Ws} <- BlockAsts ],
    Forms1 = lists:flatten(
        ?Q(["-module('@Module@').",
            "-export([",
                "render/3,",
                "render_block/4,",
                "timestamp/0,",
                "blocks/0,",
                "module/0,",
                "extends/0,",
                "extends_runtime/2,",
                "includes/0,",
                "debug_points/0,",
                "enabled_debug_points/0,",
                "content_checksum/0,",
                "is_debug_compiled/0,",
                "filename/0,",
                "mtime/0,",
                "is_autoid/0,"
                "runtime/0",
            "]).",
            "render(Vars, Blocks, Context) -> _@TemplateAst.",
            "timestamp() -> _@Now@.",
            "blocks() -> _@BlockNames@.",
            "module() -> _@Module@.",
            "extends() -> _@Extends@.",
            "extends_runtime(Vars, Context) -> _@ExtendsRuntimeAst.",
            "includes() -> _@Includes@.",
            "content_checksum() -> _@ContentChecksum@.",
            "filename() -> _@Filename@.",
            "mtime() -> _@Mtime@.",
            "is_autoid() -> _@IsAutoid@.",
            "runtime() -> _@Runtime@."
            ])),
    %% Append the block function without a second Merl substitution pass.
    %% Embedded literals (including timestamp integers starting with 909)
    %% must not be interpreted as Merl metavariables.
    Forms = Forms1 ++ [
        blocksfun(BlockAsts),
        function(debug_points, lists:usort(DebugPoints)),
        function(enabled_debug_points, EnabledDebugPoints),
        function(is_debug_compiled, IsDebugCompiled)
    ],
    %% Keep filenames as literal data instead of parsing them as Erlang source.
    FileAttribute = erl_syntax:attribute(erl_syntax:atom(file), [
        erl_syntax:string(unicode:characters_to_list(Filename)),
        erl_syntax:integer(1)
    ]),
    [erl_syntax:set_pos(FileAttribute, 1) | Forms].

blocksfun(Blocks) ->
    Clauses = [
        ?Q("(_@BlockName@, Vars, Blocks, Context) -> _@BlockAst")
        || {BlockName, BlockAst, _BlockWs} <- Blocks
    ] ++ [
        ?Q("(_BlockName, _Vars, _Blocks, _Context) -> <<>>")
    ],
    erl_syntax:function(erl_syntax:atom(render_block), Clauses).

function(Name, Value) ->
    erl_syntax:function(
        erl_syntax:atom(Name),
        [erl_syntax:clause([], none, [erl_syntax:abstract(Value)])]).
