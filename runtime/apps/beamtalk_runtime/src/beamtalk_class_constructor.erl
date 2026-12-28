%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_constructor).

%%% **DDD Context:** Object System Context

-moduledoc """
What a class-side constructor send (`new`, `new:`, `startLink`, `startLink:`) runs. Like every
class method it runs in the calling process, which owns what it creates (ADR 0167 §4). The
send reaches it through `beamtalk_class_dispatch_caller:run_method/4`.
""".

-include("beamtalk.hrl").

-export([is_constructor/1, run/3]).

-type class_name() :: atom().

-doc "Whether `Selector` is one of the four constructor selectors.".
-spec is_constructor(atom()) -> boolean().
is_constructor(new) -> true;
is_constructor('new:') -> true;
is_constructor(startLink) -> true;
is_constructor('startLink:') -> true;
is_constructor(_Selector) -> false.

-doc """
Run the constructor in the calling process and answer `{ok, Result}` or `{error, _}`, which
`beamtalk_class_dispatch` turns into the send's result. Nothing is raised: a non-local return
and a script exit are answered as errors, which the caller throws again
(`beamtalk_class_dispatch:class_reply/1`). The class is read from its row now, so a send
that waited for a reload runs the new code.

An abstract class refuses `new` and `new:`. Where the look-up of either ends at no method of
the user's, the constructor the compiler generated runs, or the generic instance of a
`ClassBuilder` class is made (ADR 0170 §1). With another number of arguments
(`perform:withArguments:`) both are sends that no method answers, as for any class method.

`no_method`: the class does not have the class method `Selector`, so nothing ran; an
`{error, _}` always comes from something that ran. `gone`: nothing ran, because no class has
the name `ClassName` any more: it was removed or renamed since the send found it.
""".
-spec run(atom(), list(), class_name()) -> {ok, term()} | {error, term()} | no_method | gone.
run(Selector, Args, ClassName) when
    Selector =:= new, Args =:= []; Selector =:= 'new:', length(Args) =:= 1
->
    case beamtalk_class_metadata:lookup_is_abstract(ClassName) of
        {ok, true} ->
            {error, beamtalk_class_instantiation:abstract_class_error(ClassName, Selector)};
        _ ->
            Module = settled_module(ClassName),
            Generated = fun() ->
                unless_gone(ClassName, fun() -> generated(Args, ClassName, Module) end)
            end,
            case beamtalk_class_dispatch:constructor_answer(ClassName, Selector) of
                user ->
                    case beamtalk_class_dispatch:run_class_method(Selector, Args, ClassName) of
                        %% The method went away since the look-up.
                        no_method -> Generated();
                        Reply -> Reply
                    end;
                _ ->
                    Generated()
            end
    end;
run(Selector, Args, ClassName) ->
    case beamtalk_class_dispatch:run_class_method(Selector, Args, ClassName) of
        no_method -> unless_gone(ClassName, fun() -> no_method end);
        Reply -> Reply
    end.

%% The class can have moved to a module that is still loading since the send was made. This
%% waits for the load, whose end is when the class's new code can be called.
-spec settled_module(class_name()) -> module() | undefined.
settled_module(ClassName) ->
    Module =
        case beamtalk_class_metadata:lookup_module(ClassName) of
            {ok, Published} -> Published;
            not_found -> undefined
        end,
    beamtalk_class_metadata:is_code_loaded(ClassName, Module) orelse code:ensure_loaded(Module),
    Module.

%% `Answer()`, for an answer that follows from facts the class does not have, unless they are
%% missing because no class has the name.
-spec unless_gone(class_name(), fun(() -> T)) -> T | gone.
unless_gone(ClassName, Answer) ->
    case beamtalk_class_registry:class_exists(ClassName) of
        true -> Answer();
        false -> gone
    end.

%% The `new/0` or `new/1` the compiler generated, or the generic instance of a class with no
%% module. The class's own compiled `class new` runs in here too. `handle_new/3` answers an
%% `error`; an exit or a throw is caught here and answered as any other class method's is.
-spec generated(list(), class_name(), module() | undefined) -> {ok, term()} | {error, term()}.
generated(Args, ClassName, Module) ->
    try
        beamtalk_class_instantiation:handle_new(Args, ClassName, Module)
    catch
        Class:Reason:ST -> beamtalk_class_dispatch:raised_reply(Class, Reason, ST)
    end.
