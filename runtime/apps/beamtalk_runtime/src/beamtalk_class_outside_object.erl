%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_outside_object).

%%% **DDD Context:** Object System Context

-moduledoc """
One `persistent_term` flag per class that does not inherit `Object`, or once did not (BT-6998).

`x isKindOf: C` answers `true` in line for an instance of exactly `C`, because `Object` seals
`isKindOf:`. The compiler writes that answer only for a `C` that inherits `Object`, but `C`, or a
class above it, can be loaded again under `ProtoObject` and answer `isKindOf:` itself. The call sites
that were compiled before learn of it here (`is_set/1`) and send.

`beamtalk_class_metadata:publish/3` calls `note_publish/2` before the new row is visible, for the
class and for every class below it. A flag is never cleared: a class that inherits `Object` again gets
its answer from a send, which is right and only slower. While a superclass is not loaded, nothing is known and
no flag is set; the publish of that superclass sets them.
""".

-export([is_set/1, note_publish/2]).

-define(KEY(Name), {?MODULE, Name}).

-doc "Whether an instance of `Name` may answer `isKindOf:` by another method than `Object`'s.".
-spec is_set(atom()) -> boolean().
is_set(Name) ->
    persistent_term:get(?KEY(Name), false).

-doc "`Name` is about to be published with the superclass `Superclass`.".
-spec note_publish(atom(), atom()) -> ok.
note_publish('Object', _Superclass) ->
    ok;
note_publish(Name, none) ->
    set_below([Name], #{});
note_publish(Name, Superclass) ->
    Step = fun
        ('Object', _Depth) ->
            {found, inside};
        (Class, _Depth) ->
            case beamtalk_class_metadata:lookup_superclass(Class) of
                {ok, none} -> {found, outside};
                {ok, Super} -> {next, Super};
                not_found -> not_found
            end
    end,
    case beamtalk_hierarchy:walk_or_warn(Superclass, Step, outside_object, #{class => Name}) of
        {found, outside} -> set_below([Name], #{});
        _ -> ok
    end.

%% `Object` and what inherits it are below `ProtoObject`, and not outside.
-spec set_below([atom()], #{atom() => true}) -> ok.
set_below([], _Seen) ->
    ok;
set_below([Name | Rest], Seen) when Name =:= 'Object'; is_map_key(Name, Seen) ->
    set_below(Rest, Seen);
set_below([Name | Rest], Seen) ->
    ok = persistent_term:put(?KEY(Name), true),
    set_below(beamtalk_class_metadata:match_subclasses(Name) ++ Rest, Seen#{Name => true}).
