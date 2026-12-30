%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_redefine).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Changing the definition of a class that has a source file (ADR 0082, BT-6973).

A class definition says what the class is: its superclass, modifiers, header
clauses and fields. Its methods are not part of it. So a definition typed for a
class that was loaded from a file changes that much and keeps the methods and the
file, as a method save does for one method: the new text replaces the old one in
the class's stored source (the whole text of its file), the result is compiled and
installed as a reload of the file would be, and the ChangeLog entry replaces the
same text in the file when it is flushed.

A text that also defines methods, and a class without a file, are not for this
module: the text replaces the whole class (`beamtalk_repl_loader:load_class_module/3`).
""".

-export([target/1, redefine/2, comment/3, revert/3, put_back/4]).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

-type redefined() :: #{
    %% The new definition as it was recorded.
    definition := binary(),
    %% How many methods the class kept, both sides.
    methods := non_neg_integer(),
    %% The parts of the old definition the new one leaves out, for a reader.
    missing := [binary()],
    warnings := [beamtalk_repl_protocol:warning()]
}.
%% What an undo puts back, and the ChangeLog entries it undoes.
-type target() :: #{
    definition := binary(), previous := binary(), seqs := [non_neg_integer()]
}.
-export_type([redefined/0, target/0]).

-doc """
The loaded class whose definition `Expression` (as typed, UTF-8 bytes) replaces,
with the definition and the expressions after it. `none` when it is anything other
than the header and fields of one class that has a source file, then expressions.

The expressions keep their line numbers. An error when the compiler did not
answer: taken for `none`, the text could then replace the class with its methods.
""".
-spec target(string()) ->
    {ok, binary(), Definition :: binary(), Rest :: binary()} | none | {error, binary()}.
target(Expression) ->
    Source = list_to_binary(Expression),
    %% Spares every other expression a round trip to the compiler.
    case binary:match(Source, <<"subclass:">>) of
        nomatch ->
            none;
        _ ->
            case beamtalk_compiler:leading_class_definition(Source) of
                {ok, {ClassName, End}} ->
                    case has_file(ClassName) of
                        true ->
                            <<Definition:End/binary, Rest/binary>> = Source,
                            {ok, ClassName, Definition, below(Definition, Rest)};
                        false ->
                            none
                    end;
                {ok, none} ->
                    none;
                {error, _Reason, Message} ->
                    {error, Message}
            end
    end.

%% `Rest` at the lines it has below `Definition`, empty when it is only blank.
-spec below(binary(), binary()) -> binary().
below(Definition, Rest) ->
    case string:is_empty(string:trim(Rest)) of
        true ->
            <<>>;
        false ->
            <<
                (binary:copy(<<"\n">>, length(binary:matches(Definition, <<"\n">>))))/binary,
                Rest/binary
            >>
    end.

-spec has_file(binary()) -> boolean().
has_file(ClassName) ->
    case ?ENTRIES:class_module(ClassName) of
        {ok, Module} ->
            ?ENTRIES:class_source_file(ClassName) =/= nil andalso
                not beamtalk_class_registry:is_stdlib_module(Module);
        error ->
            false
    end.

-doc """
Give `ClassName` the header and fields of `Definition` (a text `target/1`
accepts) and keep its methods. Nothing changes when the class does not compile
with them.
""".
-spec redefine(binary(), binary()) -> {ok, redefined()} | {error, term()}.
redefine(ClassName, Typed) ->
    %% The author is the caller's: resolved outside the job the edit runs in.
    Author = beamtalk_refactor_support:current_author_context(),
    edit_source(ClassName, fun(Source) ->
        Named = beamtalk_repl_loader_renamed:with_new_names(Typed, [ClassName]),
        maybe
            {ok, Definition, Refusal} ?= lay_out(Source, ClassName, Named),
            {ok, _} = Done ?= redefine_source(ClassName, Source, Definition, Author),
            ok = Refusal(),
            Done
        end
    end).

%% `Definition` is recorded as it is.
-spec redefine_source(binary(), binary(), binary(), beamtalk_refactor_support:author()) ->
    {ok, redefined()} | {error, term()}.
redefine_source(ClassName, Source, Definition, Author) ->
    maybe
        {ok, #{merged := Merged, methods := Methods, missing := Missing} = Change} ?=
            replace_definition(Source, ClassName, Definition),
        Entry = ?ENTRIES:class_def_entry(ClassName, Source, Change, Author),
        Log = #{
            emit => fun() -> ?ENTRIES:emit_class_def_entry(Entry) end,
            class => ClassName
        },
        {ok, Warnings} ?=
            case install(ClassName, Merged, #{log => Log}) of
                {error, Reason} -> {error, explain(Reason, ClassName, Missing)};
                Installed -> Installed
            end,
        ok = beamtalk_repl_loader_methods:maybe_autoflush(durable),
        {ok, #{
            definition => Definition,
            methods => Methods,
            missing => Missing,
            warnings => Warnings ++ ?ENTRIES:class_def_warnings(Entry)
        }}
    end.

-doc """
Give `ClassName` the comment `Comment`, plain text without the `///`, and keep its
definition and methods (BT-7490). It is a redefinition with the header and fields the
class has: the entry, the undo and the flush are those of `redefine/2`. Those parts stay
as they are written, also when `beamtalk fmt` would lay them out in another way.

The class has to come from a file: a comment is worth keeping only where it can be saved.
""".
-spec comment(binary(), binary(), beamtalk_refactor_support:author()) ->
    {ok, redefined()} | {error, term()}.
comment(ClassName, Comment, Author) ->
    case has_file(ClassName) of
        true ->
            edit_source(ClassName, fun(Source) ->
                maybe
                    {ok, Definition} ?= definition(Source, ClassName),
                    Documented = <<(doc_lines(Comment))/binary, Definition/binary>>,
                    redefine_source(ClassName, Source, Documented, Author)
                end
            end);
        false ->
            {error, beamtalk_repl_errors:class_source_not_available(ClassName)}
    end.

-spec definition(binary(), binary()) -> {ok, binary()} | {error, {compile_error, binary()}}.
definition(Source, ClassName) ->
    case beamtalk_compiler:class_definition_source(Source, ClassName) of
        {ok, Definition, _Fields, _Comment} -> {ok, Definition};
        {error, _Reason, Message} -> {error, {compile_error, Message}}
    end.

%% Every line gets its own `///`, so no text can end the comment and become code.
-spec doc_lines(binary()) -> binary().
doc_lines(Comment) ->
    Lines = binary:split(Comment, [<<"\r\n">>, <<"\n">>, <<"\r">>], [global]),
    <<<<(doc_line(string:trim(Line, trailing)))/binary>> || Line <- Lines>>.

-spec doc_line(binary()) -> binary().
doc_line(<<>>) -> <<"///\n">>;
doc_line(Line) -> <<"/// ", Line/binary, "\n">>.

-doc """
Undo a redefinition: put the definition a ChangeLog entry replaced in the place of
the one it installed. Writes no entry of its own.

`Target` finds both texts and the entries that this undoes, `Retire` retires those.
Both run inside the edit: another definition of the class lands either before the
target is looked up or after its entries are retired, so no entry is retired
that was not undone, and none that was undone stays pending.
""".
-spec revert(binary(), fun(() -> {ok, target()} | {error, term()}), fun(([Seq]) -> Retired)) ->
    {ok, [Seq], Retired} | {error, term()}
when
    Seq :: non_neg_integer().
revert(ClassName, Target, Retire) ->
    edit_source(ClassName, fun(Source) ->
        maybe
            {ok, #{definition := Definition, previous := Previous, seqs := Seqs}} ?= Target(),
            {ok, Merged} ?= put_back(Source, ClassName, Definition, Previous),
            {ok, _Warnings} ?= install(ClassName, Merged, #{}),
            {ok, Seqs, Retire(Seqs)}
        end
    end).

-doc """
`Source` with the definition `Previous` in the place of the one that `Definition`
installed. `Previous` has the `///` comment of the class only if it had one.
""".
-spec put_back(binary(), binary(), binary(), binary()) ->
    {ok, binary()} | {error, {compile_error, binary()}}.
put_back(Source, ClassName, Definition, Previous) ->
    maybe
        {ok, #{span := #{start := Start, 'end' := End}}} ?=
            replace_definition(Source, ClassName, Definition),
        {ok,
            beamtalk_workspace_span:splice(
                Source, {Start, End}, beamtalk_workspace_reshape:ensure_trailing_newline(Previous)
            )}
    end.

%% Run `Fun` with the class's stored source as one edit of the single writer.
-spec edit_source(binary(), fun((binary()) -> Result)) -> Result | {error, term()}.
edit_source(ClassName, Fun) ->
    beamtalk_repl_loader_support:edit_module_classes(
        [ClassName],
        fun() ->
            case beamtalk_workspace_class_source:find(ClassName) of
                undefined ->
                    {error, beamtalk_repl_errors:class_source_not_available(ClassName)};
                Source ->
                    Fun(beamtalk_repl_loader_support:encode_source(Source))
            end
        end,
        fun(Busy) -> {error, Busy} end
    ).

%% `Definition` as `beamtalk fmt` lays it out in the file of the class (BT-7486), and what
%% tells the user when the formatter refused it: then it stays as typed. Its body is
%% indented first, as `replace_definition/3` does it: the REPL passes on typed lines
%% without their leading blanks.
-spec lay_out(binary(), binary(), binary()) ->
    {ok, binary(), fun(() -> ok)} | {error, {compile_error, binary()}}.
lay_out(Source, ClassName, Definition) ->
    maybe
        {ok, #{replacement := Indented}} ?= replace_definition(Source, ClassName, Definition),
        File = ?ENTRIES:class_source_file(ClassName),
        case beamtalk_workspace_layout:typed(Indented, File) of
            {ok, Text} ->
                {ok, Text, fun() -> ok end};
            {refused, Text, Why} ->
                {ok, Text, fun() ->
                    What = <<"The definition of ", ClassName/binary>>,
                    beamtalk_workspace_layout:note_refused(What, Why, File)
                end}
        end
    end.

-spec replace_definition(binary(), binary(), binary()) ->
    {ok, beamtalk_compiler_port:class_replacement()} | {error, {compile_error, binary()}}.
replace_definition(Source, ClassName, Definition) ->
    case beamtalk_compiler:replace_class_definition(Source, ClassName, Definition) of
        {ok, _} = Ok -> Ok;
        {error, _Reason, Message} -> {error, {compile_error, Message}}
    end.

%% Compile `Merged`, the whole text of the class's file, and install it with the
%% file it came from. `LogStep` is the journal step's ChangeLog part, if any.
-spec install(binary(), binary(), map()) ->
    {ok, [beamtalk_repl_protocol:warning()]} | {error, term()}.
install(ClassName, Merged, LogStep) ->
    Source = beamtalk_repl_loader_support:source_text(Merged),
    {ModuleName, SourcePath} = beamtalk_repl_loader_support:patch_module_target(ClassName),
    Path = beamtalk_repl_loader_support:source_path_or_empty(SourcePath),
    case beamtalk_repl_compiler:compile_class_file(Source, Path, ModuleName) of
        {ok, Binary, Classes, Module, Warnings} ->
            %% Before the load: the shape the new one is compared with.
            beamtalk_repl_loader_recheck:prime_shape_capture(Classes),
            Step = LogStep#{
                module => Module,
                classes => Classes,
                binary => Binary,
                source_path => SourcePath,
                sources => [
                    {beamtalk_repl_loader_support:normalize_class_source_key(Name), Source}
                 || #{name := Name} <- Classes
                ]
            },
            case beamtalk_repl_loader_support:install_step(Step, #{}) of
                {ok, InstallWarnings} -> {ok, Warnings ++ InstallWarnings};
                {error, _} = Error -> Error
            end;
        {ok, protocol_definition, _, _} ->
            {error, {compile_error, <<ClassName/binary, " is not defined by its source">>}};
        {error, _} = Error ->
            Error
    end.

%% A compile error of the class with its new definition, for the user. The usual one
%% is a method that uses a field which is gone: name those methods.
-spec explain(term(), binary(), [binary()]) -> term().
explain({compile_error, Message}, ClassName, Missing) when is_binary(Message) ->
    Removed = [
        Field
     || <<"field ", Field/binary>> <- Missing,
        binary:match(Message, <<"unknown field `", Field/binary, "`">>) =/= nomatch
    ],
    Why =
        case Removed of
            [] ->
                %% The lines are those of the whole class, not of the text that was typed.
                [<<"Lines are counted in the text of its file.\n">>, Message];
            _ ->
                [
                    lists:join(<<", ">>, [
                        [<<"the field `">>, F, <<"` is used by ">>, users(ClassName, F)]
                     || F <- Removed
                    ]),
                    <<
                        ". Change those methods first, or change the class in its file and "
                        "load it.\n"
                    >>,
                    Message
                ]
        end,
    {compile_error,
        iolist_to_binary([
            ClassName, <<" does not compile with this definition, so nothing changed: ">>, Why
        ])};
explain(Reason, _ClassName, _Missing) ->
    Reason.

%% The live methods of the class that read or write `Field`, for a message.
-spec users(binary(), binary()) -> iodata().
users(ClassName, Field) ->
    Class = binary_to_existing_atom(ClassName, utf8),
    Sides = [
        {instance, <<>>, beamtalk_runtime_api:local_instance_methods(Class)},
        {class, <<"class ">>, beamtalk_runtime_api:local_class_methods(Class)}
    ],
    Users = [
        [<<"`">>, Prefix, atom_to_binary(Selector, utf8), <<"`">>]
     || {Side, Prefix, Selectors} <- Sides,
        Selector <- lists:sort(Selectors),
        uses_field(beamtalk_runtime_api:compiled_method(Class, Side, Selector), Field)
    ],
    case Users of
        [] -> <<"its methods">>;
        _ -> lists:join(<<", ">>, Users)
    end.

-spec uses_field(term(), binary()) -> boolean().
uses_field(#{'__source__' := Source}, Field) when is_binary(Source) ->
    lists:any(
        fun(Find) ->
            case Find(Source, Field) of
                {ok, [_ | _]} -> true;
                _ -> false
            end
        end,
        [
            fun beamtalk_compiler:find_field_readers_in_source/2,
            fun beamtalk_compiler:find_field_writers_in_source/2
        ]
    );
uses_field(_Method, _Field) ->
    false.
