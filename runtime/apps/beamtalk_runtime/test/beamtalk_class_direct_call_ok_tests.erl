%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_direct_call_ok_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
ADR 0142 Phase 1a (BT-4299), ADR 0153 Phase 3a (BT-5158):
`beamtalk_class_shadow_flags:direct_call_ok/2` holds exactly while the class
is ready and not shadowed by an ADR 0084 runtime fun. Class variables, and the
class's superclass chain, are no input. Its derived flag is erased on every
class-metadata write for the class: reload, a class-side `removeSelector:`
and installing a class-side fun. One test per trigger.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-define(HELPER, beamtalk_class_dispatch_test_helper).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

class_info(Meta) ->
    #{
        superclass => none,
        module => ?HELPER,
        class_methods => #{testSelf => #{arity => 0}},
        meta => Meta
    }.

tag(Name) -> beamtalk_class_registry:class_object_tag(Name).

ok(Name) -> beamtalk_class_shadow_flags:direct_call_ok(tag(Name), Name).

%% Install the derived flag (a send does it lazily) and assert it is up.
install(Name) ->
    _ = beamtalk_class_shadow_flags:shadow_free(tag(Name), Name),
    ?assert(beamtalk_class_shadow_flags:is_direct_flag_set(tag(Name))).

direct_call_ok_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"class-variable metadata is no input (ADR 0153)", fun() ->
            Stateful = beamtalk_test_class:start('Bt5158Stateful', class_info(#{})),
            Late = beamtalk_test_class:start(
                'Bt5158Late', class_info(#{class_field_kinds => #{cache => late}})
            ),
            try
                ?assert(ok('Bt5158Stateful')),
                ?assert(ok('Bt5158Late')),
                Tag = tag('Bt5158Stateful'),
                ?assert(beamtalk_class_shadow_flags:shadow_free(Tag, 'Bt5158Stateful')),
                ?assert(
                    beamtalk_class_dispatch:class_self_direct_ok(
                        'Bt5158Stateful', Tag, 'Bt5158Stateful', foo
                    )
                )
            after
                beamtalk_test_class:stop_graceful(Stateful),
                beamtalk_test_class:stop_graceful(Late)
            end
        end},
        {"an unresolvable superclass chain is no input (BT-5154 window closed)", fun() ->
            %% Before ADR 0153 the derived flag failed closed on a chain whose
            %% facts were unpublished; now only readiness and shadows count.
            Name = 'Bt5158NoChain',
            Tag = tag(Name),
            beamtalk_class_metadata:new(),
            ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Bt5158Missing', false),
            _ = persistent_term:erase(Tag),
            try
                ?assert(beamtalk_class_shadow_flags:direct_call_ok(Tag, Name)),
                ?assertEqual(true, beamtalk_class_shadow_flags:direct_flag_value(Tag)),
                %% A shadow still bars it, and erases the derived flag first.
                ok = beamtalk_class_shadow_flags:set(runtime_fun, Name),
                ?assertNot(beamtalk_class_shadow_flags:is_direct_flag_set(Tag)),
                ?assertNot(beamtalk_class_shadow_flags:direct_call_ok(Tag, Name)),
                ?assertNot(beamtalk_class_shadow_flags:shadow_free(Tag, Name))
            after
                beamtalk_class_shadow_flags:clear(runtime_fun, Name),
                beamtalk_test_class_row:delete(Name),
                persistent_term:erase(Tag)
            end
        end},
        {"trigger: reload erases the derived flag", fun() ->
            Name = 'Bt4299Reload',
            ClassName = beamtalk_test_class:start(Name, class_info(#{})),
            try
                install(Name),
                {ok, _} = beamtalk_object_class:update_class(Name, #{module => ?HELPER, meta => #{}}),
                ?assertNot(beamtalk_class_shadow_flags:is_direct_flag_set(tag(Name))),
                ?assert(ok(Name))
            after
                beamtalk_test_class:stop_graceful(ClassName)
            end
        end},
        {"trigger: installing a class-side fun erases the derived flag", fun() ->
            Name = 'Bt4299PutClassMethod',
            ClassName = beamtalk_test_class:start(Name, class_info(#{})),
            try
                install(Name),
                ok = beamtalk_test_class_row:install_class_fun(ClassName, bt4299_patched, fun(_) ->
                    ok
                end),
                ?assertNot(beamtalk_class_shadow_flags:is_direct_flag_set(tag(Name))),
                ?assertNot(ok(Name))
            after
                beamtalk_test_class:stop_graceful(ClassName)
            end
        end},
        {"trigger: class-side removeSelector: erases the derived flag", fun() ->
            Name = 'Bt4299RemoveSelector',
            ClassName = beamtalk_test_class:start(Name, class_info(#{})),
            MetaObj = beamtalk_class_object:new_meta(Name),
            InstObj = beamtalk_class_object:new(Name),
            try
                install(Name),
                %% Instance side does not touch the class-side flag.
                absent = beamtalk_class_refactor:classRemoveSelectorIfAbsent(
                    InstObj, bt4299_absent, fun() -> absent end
                ),
                ?assert(beamtalk_class_shadow_flags:is_direct_flag_set(tag(Name))),
                absent = beamtalk_class_refactor:classRemoveSelectorIfAbsent(
                    MetaObj, bt4299_absent, fun() -> absent end
                ),
                ?assertNot(beamtalk_class_shadow_flags:is_direct_flag_set(tag(Name))),
                ?assert(ok(Name))
            after
                beamtalk_test_class:stop_graceful(ClassName)
            end
        end},
        {"ADR 0166: the derived key a compiled self-send reads is derived_key/1", fun() ->
            %% The compiler spells the key as the metaclass tag
            %% (`util::metaclass_tag`); the Rust side asserts its emitted read
            %% against the same fixture
            %% (`class_self_send_read_key_matches_derived_key_fixture`).
            Cases = beamtalk_test_corpus:load_json_fixture([
                "runtime",
                "apps",
                "beamtalk_runtime",
                "test",
                "fixtures",
                "class_registered_name_conformance.json"
            ]),
            ?assert(length(Cases) > 0),
            lists:foreach(
                fun(#{<<"class">> := Class, <<"tag">> := Tag}) ->
                    Name = binary_to_atom(Class, utf8),
                    ?assertEqual(
                        binary_to_atom(Tag, utf8), beamtalk_class_shadow_flags:derived_key(Name)
                    )
                end,
                Cases
            ),
            %% The key the module installs is that key.
            Name = 'Bt6606Install',
            ClassName = beamtalk_test_class:start(Name, class_info(#{})),
            try
                install(Name),
                ?assertEqual(
                    true,
                    persistent_term:get(beamtalk_class_shadow_flags:derived_key(Name), false)
                )
            after
                beamtalk_test_class:stop_graceful(ClassName)
            end
        end},
        {"ADR 0166: a derived key of true implies class_self_direct_ok answers true", fun() ->
            %% The inline read replaces the guard on a hit, so it must never
            %% say `true` where the guard says `false`, in any class state.
            Name = 'Bt6606Implies',
            Key = beamtalk_class_shadow_flags:derived_key(Name),
            Check = fun() ->
                case persistent_term:get(Key, false) of
                    true ->
                        ?assert(
                            beamtalk_class_dispatch:class_self_direct_ok(
                                Name, Key, Name, testSelf
                            )
                        );
                    _ ->
                        ok
                end
            end,
            ClassName = beamtalk_test_class:start(Name, class_info(#{})),
            MetaObj = beamtalk_class_object:new_meta(Name),
            try
                Check(),
                install(Name),
                ?assertEqual(true, persistent_term:get(Key, false)),
                Check(),
                %% A runtime fun raises the shadow and erases the key first.
                ok = beamtalk_test_class_row:install_class_fun(ClassName, bt6606_patched, fun(_) ->
                    ok
                end),
                ?assertEqual(false, persistent_term:get(Key, false)),
                Check(),
                ?assertNot(beamtalk_class_dispatch:class_self_direct_ok(Name, Key, Name, testSelf)),
                %% A reload and a class-side removeSelector: erase it.
                {ok, _} = beamtalk_object_class:update_class(Name, #{module => ?HELPER, meta => #{}}),
                Check(),
                absent = beamtalk_class_refactor:classRemoveSelectorIfAbsent(
                    MetaObj, bt6606_absent, fun() -> absent end
                ),
                ?assertEqual(false, persistent_term:get(Key, false)),
                Check()
            after
                beamtalk_test_class:stop_graceful(ClassName)
            end,
            %% Row removal.
            ?assertEqual(false, persistent_term:get(Key, false))
        end},
        {"row removal drops the derived flag", fun() ->
            Name = 'Bt4299Delete',
            ClassName = beamtalk_test_class:start(Name, class_info(#{})),
            install(Name),
            beamtalk_test_class:stop_graceful(ClassName),
            ?assertNot(beamtalk_class_shadow_flags:is_direct_flag_set(tag(Name)))
        end}
    ]}.
