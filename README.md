Template Compiler for Erlang / Elixir
=====================================

![Test](https://github.com/zotonic/template_compiler/workflows/Test/badge.svg)

This is the template compiler used by [The Erlang Content Management Framework and CMS Zotonic](https://zotonic.com/).

This compiler is a complete rewrite of the erlydtl fork used in Zotonic. In contrast with ErlyDTL the template_compiler generates small Erlang modules which are shared between different templates and sites.

Building
--------

Run `make`.
To test, run: `make test`

To use in your project with rebar3, use the [Hex package](https://hex.pm/packages/template_compiler):

```erlang
{deps, [
    template_compiler
]}.
```

Or directly from git:

```erlang
{deps, [
    {template_compiler, {git, "https://github.com/zotonic/template_compiler", {branch, "master"}}}.
]}.
```

Template Language
-----------------

The template language is largely the same as Django Template Language with some additions:

 * Runtime includes, all templates are compiled to separate BEAM modules
 * `overrules` to override same-named templates
 * translation tags `{_ my translatable text _}`, `{% include "a.tpl" arg=_"my translatable text" %}`,
   and {% trans "Hello {name}" name=author.name %} with optional plural translations

Runtime Just in Time compilation
---------------------------------

The template_compiler is a runtime compiler. It compiles templates from source files to in-memory BEAM modules.
Templates are re-compiled if the source file changes or new translation strings are loaded.

Templates are compiled to functions containinge entry point to all blocks.

A template like:

```django
Hello
{% block a %}this is block a{% endblock %}
World
{% block b %}this is block b{% endblock %}
{% optional include "foo.tpl" %}
```

Will be compiled to an Erlang module with the following structure:


```erlang
-module(tpl_7bae8076a5771865123be7112468b79e9d78a640).
-export([
    render/3,
    render_block/4,
    timestamp/0,
    blocks/0,
    module/0,
    extends/0,
    includes/0,
    debug_points/0,
    enabled_debug_points/0,
    content_checksum/0,
    is_debug_compiled/0,
    filename/0,
    mtime/0,
    is_autoid/0,
    runtime/0
]).

%% The main render function.
render(Args, BlockMap, Context) -> [ ... ].

%% Render functions per block, the 'Blocks' is a block trace used internally.
render_block(a, Vars, Blocks, Context) -> [ ... ];
render_block(b, Vars, Blocks, Context) -> [ ... ];
render_block(_, _Vars, _Blocks, _Context) -> <<>>.

%% Timestamp on module compilation (os:timestamp/0)
timestamp() -> {1574,685843,340548}.

%% Block defined in this template.
blocks() -> [ a, b ].

%% The module name
module() -> tpl_7bae8076a5771865123be7112468b79e9d78a640.

%% The template that this template extends on.
extends() -> undefined.

%% The templates that this template includes.
%% Includes which use variable names for the template name are not listed.
includes() -> [
        #{
            template => <<"foo.tpl">>,
            line => 5,
            column => 20,
            method => optional,   % normal | all | optional
            is_catinclude => false
        }
    ].

%% All possible debug checkpoints in this template module.
debug_points() -> [
        {<<"foo/bar/a.tpl">>, 1, 1},
        {<<"foo/bar/a.tpl">>, 3, 5}
    ].

%% The subset of debug checkpoints enabled when this module was compiled.
enabled_debug_points() -> #{
        {3, 5} => true
    }.

%% Content checksum of the compiled template source.
content_checksum() -> <<"...">>.

%% Flag if the template was compiled with debug checkpoints enabled.
is_debug_compiled() -> false.

%% The filename of this template
filename() -> <<"foo/bar/a.tpl">>.

%% The modification time of the template file on compilation
mtime() - {{2023,9,28},{11,51,49}}.

%% Flag if the autoid ("#id") construct is used in this template.
is_autoid() -> false.

%% Runtime module this template is linked against.
runtime() -> template_compiler_runtime.
```

The module includes debug information so that stack traces show the correct template file and line number.


Runtime Module
--------------

The template_compiler uses a runtime module which implements template lookup and vatiable resolution methods.
There is a default runtime module in `template_compiler_runtime`.

The runtime can also implement tracing hooks:

 * `trace_compile/4` is called when a template module is compiled.
 * `trace_render/3` is called when a template is rendered or included.
 * `trace_block/4` is called when a block function is rendered.
 * `trace_debug/3` is called as `trace_debug(SrcPos, Vars, Context)` when an enabled debug checkpoint is hit.


How to use
----------

Render a template to an iolist:

```erlang
Vars = #{ <<"a">> => 1 },           % Template variables, use a map
Options = [],                       % Render and compilation options
Context = your_request_context,     % Context passed to the runtime module and filters
{ok, IOList} = template_compiler:render("hello.tpl", Vars, Options, Context).
```

The `template_compiler:render/4` function looks up the template, ensures it is compiled, and then
calls the compiled render function of the template or the templates it extends (which are also compiled etc.).


#### Compile a template to a module

Use `template_compiler:compile_file/3` and `template_compiler:compile_binary/4` to compile a template file or in-memory binary to a module:

```erlang
{ok, Module} = template_compiler:compile_binary(<<"...">>, Filename, Options, Context).
```

The Filename is used to reference the compiled binary.


#### Syntax highlighted HTML

Use `template_compiler:highlight_file/1` to return syntax highlighted HTML for a template source file:

```erlang
{ok, Html} = template_compiler:highlight_file("/full/path/to/hello.tpl").
```

This returns an HTML binary generated by tokenizing the source and merging syntax annotations back into
the original template text.

Use `template_compiler:highlight_binary/2` to highlight an in-memory template source:

```erlang
{ok, Html} = template_compiler:highlight_binary(<<"Hello {{ name }}">>, <<"hello.tpl">>).
```

The filename argument is used for source positions in the generated output.

For a convenience variant without an explicit filename:

```erlang
{ok, Html} = template_compiler:highlight_binary(<<"Hello {{ name }}">>).
```

This uses a dummy template filename internally.

Use `template_compiler:highlight_module/1` to return syntax highlighted HTML for an already compiled template module:

```erlang
{ok, Mod} = template_compiler:lookup(TemplateFilename, Options, Context),
{ok, Html} = template_compiler:highlight_module(Mod).
```

When highlighting a compiled template module, the highlighter also reads the module's `debug_points/0`
callback and inserts checkbox inputs for those source positions in the generated HTML. The checkbox
value is `Line:Column`.


#### Force recompilation

Sometimes (for example when template lookups or translations are changed) it is necessary to check all templates if they
need to be recompiled.

For this are the flush functions:

 * `template_compiler:flush()` forces a check on all templates.
 * `template_compiler:flush_debug()` forces a recheck of all templates currently compiled with debug checkpoints enabled.
 * `template_compiler:flush_debug(ContextName)` forces a recheck of debug-compiled templates for the given context name.
 * `template_compiler:flush_file(TemplateFile)` forces check on the given template.
 * `template_compiler:flush_context(Context)` forces check on templates compiled within the given request context.

The compiler calculates a checksum of the template tokens after expanding translations.
The generated module identity includes this checksum, the filename, runtime, context-variable
configuration, compiler version, and enabled debug points. Sites with identical expanded
content and compilation settings reuse the same loaded module without compiling it again.
Different translations produce distinct modules; changing one site's catalog cannot replace
another site's compiled translations. Lookup mappings and invalidation remain site-specific.
Only translations referenced by the template affect its checksum.

Custom runtime compilation hooks must produce the same code for the same tokens and runtime
configuration. Read site-specific values from the render context rather than embedding them
in `compile_map_nested_value/3`; those embedded values are not part of the token checksum.

Each distinct content/settings combination creates a module name atom. Reverting to an earlier
combination reuses its name, but atoms are not garbage-collected. Long-running development
nodes with many template edits can therefore accumulate module names; flushing lookup caches
does not reclaim them.


#### Debug options

Templates can optionally be compiled with specific debug checkpoints enabled:

```erlang
Options = [
    {debug_points, [
        {3, 5}
    ]}
].
```

The supported debug-related options are:

 * `{debug_points, all | [{Line, Column}] | map()}` selects which checkpoints are compiled into the current template module.
   Lists are internally converted to a map for quick lookup.
   This option is meant for explicit compilation via `compile_file/3` or `compile_binary/4`.
   Rendering does not automatically recompile a template when this option changes.
   When the option is empty (the default), templates are compiled without debug checkpoints.

All possible checkpoints are always still available through the compiled module metadata, even when no
debug checkpoints are enabled in the generated code.

When a compiled debug checkpoint is hit, the runtime callback `trace_debug(SrcPos, Vars, Context)` is called.
`Vars` contains the current template variables at that point, and `SrcPos` contains the source filename,
line and column of the checkpoint.

Compiled template modules expose these debug-related callbacks:

 * `debug_points/0` returns all possible `{Filename, Line, Column}` checkpoints in the module.
 * `enabled_debug_points/0` returns the enabled checkpoint subset used when compiling the module as `{Line, Column}` keys.
 * `is_debug_compiled/0` returns `true` if the template was compiled with one or more debug checkpoints enabled.

To enable or disable checkpoints for a specific template, recompile that template explicitly with the
desired `debug_points` option. This is a per-template operation. Included or composed templates keep
their own compile-time debug configuration and must be recompiled separately if you want debug checkpoints
inside those templates as well.

After a debugging session, `template_compiler:flush_debug/0` can be used to clear all cached
modules that are compiled with debug checkpoints enabled. The next render of those templates
recompiles them without debug checkpoints.


Template language and Tags
==========================

**For more complete documentation see Zotonic: https://docs.zotonic.com/en/latest/developer-guide/templates.html**

Below is a short list of tags and explanation of template include / extend.

The `template_compiler` package compiles `default`, `default_if_none`,
`default_if_undefined`, and `if` directly. Other filters are supplied by the host application.
The `if` filter, `{{ value|if:then_value:else_value }}`, uses the runtime's boolean
conversion and only evaluates the selected branch.

Variables
---------

Variables are surrounded by `{{` and `}}` (double braces):

```django
Hello, I’m {{ first_name }} {{ last_name }}.
```

When rendering this template, you need to pass the variables to it. If you pass “James” for
`first_name` and “Bond” for `last_name`, the template renders to:

```
Hello, I’m James Bond.
```

Instead of strings, variables can also be objects that contain attributes. To access the attributes, use dot notation:

```django
{{ article.title }} was created by {{ article.author.last_name }}
```

The `article` could have been passed as a proplist or map in the _Vars_ for the template render function:

```erlang
#{
    <<"article">> => #{
        <<"title">> => <<"My title"/utf8>>,
        <<"author">> => #{
            <<"id">> => 1234,
            <<"last_name">> => <<"Janssen">>
        }
    }
}.
```

Values and expressions
----------------------

Expressions can use different values types:

 * Variables (see above)
 * Number: `123`
 * String: `"hello"` or `'hello'`
 * Translatable string: `_"Hello"` (see below)
 * List:  `[ 1, 2, 3 ]`
 * Map, using Elixir syntax: `%{ a: 1, b: 2 }` where the keys will become binary strings
   equivalent to the Erlang map: `#{ <<"a">> => 1, <<"b">> => 2 }`
 * Map, using strings as keys: `%{ "foaf:name":"Hello" }`
 * Erlang atom: <tt>&grave;a&grave;</tt> (quoted using backticks)
 * Tagged value list: `{mytag a=1 b=2}`, this translates to Erlang `{mytag, [{a,1}, {b,2}]}`
 * Unique generated id: `#foo` - an unique prefix is used for each template
 * Model calls `m.rsc.foo`
 * Model calls with an optional argument `m.rsc.foo::bar`

Translatable texts
------------------

There are three ways translatable texts can be used.

As a tag embedded in the text of the template:

```django
{_ This text is translatable _}
```

As double quoted string prefixed with a '_', where you could also use a string:

```django
{% include "_a.tpl" title=_"Translatable text" %}
```

As a text with arguments:

```django
{% trans "Hello {foo}, Bye" foo=author.name_full %}
```

Note: to show a `{` or `}` in a `trans` tag text then double it to `{{`.

The `trans` tag is compiled to code so very efficient.

Plural translations
-------------------

The `trans` tag also accepts two English source strings:

```django
{% trans "{n} hour ago" "{n} hours ago" n=hours %}
```

The two string form requires `n`, a non-negative integer. Its expression is evaluated once
and reused for selection and `{n}` interpolation. Translations may contain any number
of plural forms.

Runtimes can implement the optional `get_plural_translations/3` callback, returning
`{trans, [{Language, {Rule, FormsTuple}}]}`. The runtime's catalog loader parses
and validates plural rules; the compiler only evaluates the supplied AST.
For Zotonic, `z_gettext_plural:parse/1` parses a `Plural-Forms` header value.
`Rule` is `{NumberOfForms, Expression}`, where `Expression` follows the exported
`template_compiler_plural:expression()` type. For example, English uses
`{2, {'!=', n, 1}}` and Japanese uses `{1, 0}`. Forms are indexed
from zero in gettext and stored from element one in the tuple. Use `undefined`
or an empty binary for a missing translation.

Every form is compiled at template compilation time. At render time the count
selects a form using each candidate's own rule. Missing forms and invalid rule
results are skipped before `lookup_translation/3` selects the language.
The final fallback is the English source pair with the English rule. Runtimes
without the optional callback render the English sources.

`translations/1` returns plural messages as
`{{plural, Singular, Plural}, Args, SourcePosition}`. Singular messages are unchanged.

Message contexts
----------------

Runtimes can optionally implement `get_template_msgctxt(Filename, Context)` to
return a default context (`binary()`) for the selected file, or `undefined`.
An explicit template declaration overrides this default. Extraction tools can
pass the same default to `template_compiler:translations(Filename, DefaultMsgCtxt)`.

A literal `msgctxt` distinguishes messages with the same source text. Declare
one default at the start of a template, before output or blocks (an `extends`
or `overrules` tag may come before it):

```django
{% msgctxt "shop: checkout" %}
{_ Order _}
{{ _"Continue" }}
{% with_msgctxt "order: sorting" %}
    {_ Order _}
{% endwith_msgctxt %}
{% trans "Open" msgctxt="action" %}
{% trans "{n} item" "{n} items" n=count msgctxt="basket" %}
```

Defaults and nested scopes apply to `{_ ... _}`, `_"..."`, and `trans` messages.
An explicit `msgctxt` overrides the message's scope. It is a reserved tag argument,
not an interpolation value. Contexts must be literal strings. An empty string is
a valid gettext context, distinct from having no context. Included and inherited
templates use their own declarations; a caller's context is never propagated.

Optional runtime callbacks `get_translations(Text, MsgCtxt, Context)` and
`get_plural_translations(Singular, Plural, MsgCtxt, Context)` return contextual then
contextless translations per language. The language-selection callback retains
control of fallback languages. Older runtimes use their contextless callbacks.
Plural values can be `{plural_candidates, [{Rule, FormsTuple}, ...]}` to retain
different rules for contextual and contextless catalogs. The first usable form
in each language wins; the compiler precompiles every candidate.

Extraction represents contextual keys as `{context, MsgCtxt, Source}`, where
`Source` is a binary or `{plural, Singular, Plural}`. These keys map to gettext
`msgctxt` entries; no contextless duplicate is emitted for the same occurrence.


#### List translatable strings

To get a list of all translatable texts in a template use:

```erlang
template_compiler:translations(TemplateFilename).
```

This returns a list of all strings, which could be used to generate a .po file:

```erlang
[
    {<<"Hello {foo}, Bye">>, [], {<<"foo/bar.tpl">>, 1234, 5}}
].
```

Template include / extends
--------------------------

Templates can be combined to re-use parts and keep everything manageable.

#### Include

First a template can be included in another template:

```django
Hello {% include "_name.tpl" id=foobar %}
```

The template (`_name.tpl` in this case) will be included at the called spot.
All variables known at the spot of the include will be passed, with the addition of
the arguments of the include tags.

Note: in ErlyDTL the included template is compiled inline into the surrounding
template. In template_compiler the included template is compiled as a separate module.

#### Extends

You can also have a _base_ template which can be used as the basis of other templates.
The base template should define some _blocks_ that can be changed in the template
that extends the base template:

```django
{% extends "base.tpl" %}
{% block name %}Piet!{% endblock %}
```

Where the `base.tpl` could be:

```django
Hello {% block name %}...{% endblock %} world.
```

The `{% extends "..." %}` tag _must_ be the first tag in the template. Also any text
outside the block tags will be dropped. So be sure to surround replaceable parts in your
base templates with block tags.

There is a variation on `extends` where the template extends on a same-named template
of a lower priority. This is heavily used in Zotonic to extend templates in other modules.

```django
{% overrules %}
{% block name %}...{% endblock %}
```

The `overrules` is used to make it explicit that this template overrules (or extends)
another template with the same name.

#### Block

This defines a named portion of a template that can be replaced in a template that extends
(or overrules) this template:

```django
Some text
{% block myname %}
    Some text in the block that might be replaced
{% endblock %}
And text after the block
```

Blocks can be nested:

```django
Some text
{% block myname %}
    Some text in the block that might be replaced
    {% block nestedblock %}
        Text in the nested block
    {% endblock %}
    And more text in the outer block
{% endblock %}
And text after the block
```

The blocks are compiled to separate functions. The template compiler uses the template
extends chain to figure out which block-function to render from which extending template.

#### Inherit

The `{% inherit %}` tag van be used inside a block to render the same-named block in
the extended (or overruled) template.

If base.tpl is like:

```django
this is {% block a %}the base{% endblock %} template
```

And a.tpl is like:

```django
{% extends "base.tpl" %}
{% block a %}hello {% inherit %} world{% endblock %}
```

Then `a.tpl` renders like:

```
this is hello the base world template
```

#### Template compose

This includes a template, but also defines extra blocks for the template
to overrule the blocks in the template.

It is like a nameless `{% overrules %}` template, directly defined in the
template text at the spot of the include.


```django
{% compose "a.tpl" what="moon" %}
{% block a %}{{ what }}{% endblock %}
{% endcompose %}
```

And a.tpl is like:

```django
Hello {% block a %}world{% endblock %}, and bye.
```

Then the above renders:

```
Hello moon, and bye.
```

There is also a `catcompose` to use a `catinclude`:

```django
{% catcompose "a.tpl" id what="moon" %}
{% block a %}{{ what }}{% endblock %}
{% endcompose %}

```


#### If tag

Conditionally show or hide parts of a template:

```django
{% if somevar %}
    True
{% elif othervar %}
    Other var
{% else %}
    False
{% endif %}
```

The `elif` can also be written as `elseif`

#### With tag

Define a variable to be used within an enclosed part of the template:

```django
{% with someexpr as v %}
    Here v can be used as any other variable
{% endwith %}
```

This is useful for using the result of a complicated expression multiple times
or if a `forloop` (see below) iterator needs to be used in overruled blocks or
included templates.

#### For tag

Loop over a list of values, printing a comma separated list:

```django
{% for k in [ 1, 2, 3, 4 ] %}
    {{ k }}{% if nor forloop.last %},{% endif %}
{% endfor %}
```

Loop over a list of tuples (eg. `[ {a, 1}, {b, 2} ]`):

```django
<table>
{% for key, value in someproplist %}
    <tr>
        <th>{{ key|escape }}</th>
        <td>{{ value|escape }}</td>
    </tr>
{% empty %}
    <tr>
        <td>{_ Sorry, no values _}</td>
    </tr>
{% endfor %}
</table>
```

Within a forloop there is an iterator called `forloop` with the following
properties:

 * `forloop.first` true if this is the first iteration
 * `forloop.last` true if this is the last iteration
 * `forloop.counter` iteration counter, starts at `1`
 * `forloop.counter0` iteratiomn counter, starts at `0`
 * `forloop.revcounter` iteration counter, starts at `N`, ends at `1`
 * `forloop.revcounter0` iteration counter, starts at `N-1`, ends at `0`
 * `forloop.parentloop` the `forloop` parameter of the enclosing _for_ loop (if any)

**NOTE** the `forloop` iterator is only available in the template that contains
the `for` loop, it is not passed to any included or extending templates.
If you want to use it in a block or included template then explicitly assign it to
a variable using `with` or include arguments.

If the template compiler does sees that the `forloop` is not used inside the template
where the forloop is defined then the code for tracking the forloop iterators is not
generated.


#### Comment tag

Everything surrounded by the tag is excluded:

```django
{% comment %}
    Some explanation that will not be part of the compiled template
{% endcomment %}
```

Useful to disable parts of a template or add some explanatory texts.


#### Raw tag

To echo some part without rendering it:

```django
{% raw %}
    {{ hello }} {% this is }} %} echo'd as-is
{% endraw %}
```

#### Spaceless tag

Remove spaces between HTML tags:

```django
a-{% spaceless %} <a> x<span>xxx </span> </a> {% endspaceless %}-b
```

Renders as:

```html
a-<a> x<span>xxx </span></a>-b
```

#### Print tag

Print a value in `<pre>` tags, used to inspect variables or dump some value
when you are still writing the template:

```django
{% print somexpr %}
```

The expression value will be printed using `io_lib:format("~p", [ SomExpr ])`, then
escaped and surrounded with `<pre>...</pre>`.

Whitespace Handling
-------------------

- A single trailing newline is stripped, from the template, if present.
- Other whitespace, like tabs, newlines and spaces are returned unchanged.

License
=======

The template_compiler is released under the APLv2 license. See the file LICENSE for the exact terms.
