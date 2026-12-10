%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_protocol).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Protocol reload fan-out and live protocol patching for the Beamtalk REPL
(ADR 0127 §11).

Owns the atomic protocol reload (`reload_protocol_fanout/3,4`: recompile every
class that `uses:` a reloaded protocol, install them all, or roll everything
back) and the live protocol patch/remove paths
(`patch_protocol_provision/6`, `remove_protocol_provision/3`) that edit one
provision in a protocol's source and fan the result out. The two share the
fan-out machinery, which is why they live together.

Extracted from `beamtalk_repl_loader` (BT-4702). It is a client of the
loader's compile/install primitives (`compile_reload_source/4,5`,
`install_reload_result/2`, …, in `beamtalk_repl_loader_reload`), which the
single-site class paths share; the loader modules call into this module from
`reload_compile_and_load/4` (`_reload`), `install_method` and `remove_method`
(`_methods`) and `reload_method_definition` (`beamtalk_repl_loader`).
""".

-export([
    reload_protocol_fanout/3,
    reload_protocol_fanout/4,
    is_protocol_name/1,
    patch_protocol_provision/6,
    remove_protocol_provision/3,
    protocol_snapshot/0,
    recheck_users/3
]).

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

%% Why `recompile_users/4` could not move a load's classes to the reloaded
%% protocol: a user did not compile, or a user's install failed.
%% For an install failure, `Unrestored` lists the classes whose rollback also
%% failed, which may be left on the reloaded protocol (BT-5840).
-type recheck_failure() ::
    {compile, [{atom(), term()}]} | {install, atom(), term(), Unrestored :: [atom()]}.

%%% ----------------------------------------------------------------------------
%%% ADR 0127 §11 / BT-3593: atomic protocol reload fan-out
%%% ----------------------------------------------------------------------------

-doc """
Reload a protocol file and atomically fan the edit out to every loaded,
source-backed, non-stdlib user (ADR 0127 §11, "Live patching is a message
send"; BT-3593's reload-mechanics half).

`ProtocolResult` is `compile_reload_source/4`'s already-successful
`{ok, protocol_definition, ProtocolInfo}` for the just-recompiled protocol
file at `Path`; `Source` is that file's raw text. Called from
`reload_compile_and_load/4` in place of `install_reload_result/2` — a
protocol reload can never stop at installing just the protocol module the
way a class reload installs just that class, because every loaded user's
`uses:`-flattened body is baked from the protocol's OLD provisions until it,
too, recompiles.

Refuses outright, before compiling a single user, when `Path` is a stdlib
file — stdlib protocols are read-only in the workspace, mirroring
`beamtalk_repl_eval:stdlib_method_read_only_error/2`'s class-level refusal
for the same reason.

Otherwise runs two stages, per the ADR's "all-or-nothing" requirement:

1. **Compile.** Every class `beamtalk_protocol_registry:users_of/1` names for
   one of this file's protocols, that ALSO has a `beamtalk_workspace_meta`
   tracked source, is recompiled from that tracked source — `protocol_sources`
   (this protocol's just-compiled `Source`, keyed by name) merged into
   `beamtalk_repl_compiler:build_class_indexes/0`'s ordinary superclass/module
   indexes, so `uses:` flattening sees the NEW provisions (ADR 0127 §10a) —
   but NOTHING is installed yet, mirroring `beamtalk_repl_loader_rewrite:rewrite_sites/2`'s own
   compile-then-install split. A user with no tracked source (no backing
   file, or a class the workspace never loaded from one) is not a failure:
   it is recorded under `skipped` and warned about via `?LOG_WARNING`, per
   the ADR's "users without workspace source keep their old code" allowance.
   If ANY user's recompile fails, the whole reload is rejected —
   `{error, #beamtalk_error{}}` naming every failing user with its own
   diagnostic — and nothing from this call installs, not even the protocol
   itself.
2. **Install.** Only once every user has compiled does anything load: the
   protocol module first, then each user in turn, both via the same
   `install_reload_result/2` chokepoint an ordinary single-class reload
   uses — so ADR 0105's shape re-check, `beamtalk_alias_xref` refresh, and
   actor hot-reload all run exactly as they would for a ordinary reload (see
   `activate_module/4`'s own doc). Failing here is expected to be rare
   (every module reaching this stage already compiled successfully — the
   same reasoning `beamtalk_repl_loader_rewrite:rewrite_sites/2`'s doc gives for its own install pass),
   but is still handled: if install fails partway through, every module
   THIS call already installed in stage 2 — protocol included — is rolled
   back to its previous code before the error is returned, so a
   partial-install failure can never leave some users on the new provisions
   and others on the old ones. "Previous code" is recompiled from the
   previously-tracked source (`beamtalk_workspace_meta`), NOT a binary
   captured via `code:get_object_code/1` — that call reliably returns
   `error` for every REPL-loaded class (see `install_protocol_fanout`'s own
   comment). A module with no previously-tracked source (its first-ever
   load) has nothing to roll back to; it is left on the code this call just
   installed, since there is no "before" state.

Returns `{ok, AllClassNames}` — the protocol's own pseudo-class entries
followed by every successfully-installed user's, in the same
`[#{name := string(), superclass := string()}]` shape `reload_class_file/1`
already promises its callers (`:reload`, `Counter reload`, `Workspace
flush`) — so this is a drop-in superset of the single-protocol reload it
replaces, not a breaking return-shape change.

When it cannot take the protocol's or a user's lock in order (a caller already
holding a class lock gets `with_available/2` semantics, which raise rather than
wait), it installs nothing and answers `{error, class_busy_error(Key)}`
(BT-5789). A busy error raised once the locks are held propagates unchanged.
""".
-spec reload_protocol_fanout({ok, protocol_definition, map()}, string(), string()) ->
    {ok, [map()]} | {error, #beamtalk_error{}}.
reload_protocol_fanout(ProtocolResult, Path, Source) ->
    reload_protocol_fanout(ProtocolResult, Path, Source, #{}).

%% `reload_protocol_fanout/3` inside a `load_project` batch: `BatchOpts`
%% rides each user's stage-1 recompile (BT-4394). The rollback recompile
%% stays untagged: it runs only on a failed install, where re-verifying the
%% project scope on the next file costs nothing that matters.
-spec reload_protocol_fanout({ok, protocol_definition, map()}, string(), string(), map()) ->
    {ok, [map()]} | {error, #beamtalk_error{}}.
reload_protocol_fanout(
    {ok, protocol_definition, ProtocolInfo} = ProtocolResult, Path, Source, BatchOpts
) ->
    case beamtalk_repl_loader_support:is_stdlib_path(Path) of
        true ->
            {error, stdlib_protocol_reload_read_only_error(ProtocolInfo)};
        false ->
            ProtocolAtoms = protocol_atoms_from_info(ProtocolInfo),
            %% BT-5415, BT-5724: each user's stored source is read, recompiled
            %% and reloaded here, and the protocol's own module and source are
            %% replaced. Hold the protocol's and every user's edit lock
            %% throughout, with the users found under the lock, so a concurrent
            %% method save of a user or another reload of this protocol neither
            %% loses an update nor races a load. (A user's own first load,
            %% compiled against the old protocol while this runs, re-checks
            %% the protocol's source under its lock after it installs:
            %% `recheck_users/3`, BT-5743.)
            %%
            %% BT-5789: a caller already holding a class lock gets
            %% `with_available/2` semantics, which raise rather than wait for a
            %% lock it cannot take in order. That refusal answers a structured
            %% busy error, as the protocol edit entry points do (BT-5775); a
            %% busy error raised once the locks are held propagates unchanged.
            %%
            %% BT-5954: the whole reload is one edit of the single writer
            %% (ADR 0157 A2), queued behind earlier edits and run in an install
            %% job with its journal; the locks above stay inside it as the
            %% exclusion against the entry points not yet moved to the executor.
            run_protocol_edit(
                maps:get(protocols, ProtocolInfo),
                fun() ->
                    beamtalk_repl_loader_support:answer_lock_refusal(
                        fun(Locked) ->
                            with_protocol_and_users(
                                maps:get(protocols, ProtocolInfo), ProtocolAtoms, Locked
                            )
                        end,
                        fun(Held) ->
                            {TargetAtoms, SkippedNameBins} = held_fanout_targets(
                                ProtocolAtoms, Held
                            ),
                            fanout_users(
                                ProtocolResult,
                                Path,
                                Source,
                                BatchOpts,
                                ProtocolAtoms,
                                TargetAtoms,
                                SkippedNameBins
                            )
                        end,
                        fun(Busy) -> {error, Busy} end
                    )
                end,
                fun(Refusal) -> {error, Refusal} end
            )
    end.

-doc """
The protocol sources a class load compiles against: pass it to the compile
(`beamtalk_repl_loader_support:with_ambient_protocol_sources/2`) and, once the
load has installed, to `recheck_users/3`.
""".
-spec protocol_snapshot() -> #{binary() => string()}.
protocol_snapshot() ->
    beamtalk_workspace_meta:all_protocol_sources().

-doc """
Bring a class load up to date with a reload of a protocol it `uses:` that
ran while it compiled (BT-5743). `Result` is the load's result, `Classes` its
installed classes, and `Snapshot` the protocol sources it compiled against
(`protocol_snapshot/0`).

A load compiles first and takes its classes' locks only to install. A
protocol reload in between found no such user to recompile (a class becomes
a user only when it registers, at install), so the class could keep the old
provisions. So once the classes are registered, this takes their locks and
the locks of every protocol they use (`with_discovered/2`). A protocol reload
holds its protocol's lock from finding its users to recording its new source,
so under these locks it has either finished, and the source differs from
`Snapshot`, or not started, and will find and recompile these classes itself.
If a used protocol's source changed, every class here that uses a protocol is
recompiled from its stored source against the current protocol sources and
installed, as the reload's fan-out would have done. That keeps any edit made
to the class since this load installed it.

Always answers `Result`, the load's own result and REPL state: the load has
committed by now (its classes are installed and registered, their sources
stored), so a failure here cannot turn it into an error. If the recompile
fails (the reloaded protocol clashes with the class, say), the classes keep
the provisions they loaded with, and the failure is logged and reported as a
warning naming those classes and the reason (BT-5776). The warning goes to the
load's reply through the reply-warning queue of the process running the load
(`beamtalk_refactor_support:note_changelog_result/1`): an eval collects it into
its reply's warnings, and the session shell into its `load_file`/`load_source`
reply, so every surface that reports the load shows it. That holds for an install that fails part
way too: the classes already installed against the reloaded protocol, and
the one whose install failed, are recompiled against `Snapshot` and installed
again (BT-5749), so the classes are never split between the two versions. A
class whose own rollback fails is logged as an error by name
(`log_rollback_failure/3`), as is a protocol the load compiled against that
had no tracked source to roll back to; the warning names such classes apart,
as ones that may run the reloaded provisions (BT-5840). Reloading the class,
or the protocol, after resolving the clash brings them back in step.

A recheck that cannot take its locks in order (the caller already holds class
locks) is skipped. If a protocol the classes use changed since `Snapshot`, the
skip is logged and reported as a warning too (BT-5841); otherwise it is silent.
""".
-spec recheck_users(R, [map()], #{binary() => string()}) -> R.
recheck_users(Result, Classes, Snapshot) when element(1, Result) =:= ok ->
    ClassAtoms = beamtalk_repl_loader_support:class_name_atoms(Classes),
    case used_protocols(ClassAtoms) of
        [] ->
            Result;
        _ ->
            %% A caller already holding class locks (a reload inside a method
            %% removal) gets `with_available/2`, which will not wait for a
            %% protocol lock it cannot take in order. Its classes were loaded,
            %% and so registered as users, before that edit began, so a
            %% protocol reload finds them anyway. That rests on the caller's
            %% locks, which this cannot check, so when a protocol did change
            %% it says so (BT-5841). Only a refusal to take the locks skips the
            %% recheck (BT-5847). A busy error raised once they are held is not
            %% a skip: an install that raises is rolled back like a failed one
            %% (`install_fanout_users/2`), and any other is reported as an
            %% interrupted recheck. The load has committed either way, so it
            %% still answers `Result`.
            %% BT-5954: the recheck is an edit of the single writer (ADR 0157
            %% A2). Called from inside a migrated edit it runs inline in that
            %% edit's job; a refusal where nothing ran is a skipped recheck.
            Skipped = fun() ->
                warn_recheck_skipped(ClassAtoms, Snapshot),
                Result
            end,
            run_protocol_edit(
                beamtalk_repl_loader_support:class_lock_keys(Classes),
                fun() ->
                    beamtalk_repl_loader_support:answer_lock_refusal(
                        fun(Locked) -> with_recheck_locks(Classes, ClassAtoms, Locked) end,
                        fun(_Held) ->
                            try
                                recheck_users_locked(Result, ClassAtoms, Snapshot)
                            catch
                                error:{class_lock_busy, _} = Busy ->
                                    warn_recheck_interrupted(ClassAtoms, Busy),
                                    Result
                            end
                        end,
                        fun(_Busy) -> Skipped() end
                    )
                end,
                fun(_Refusal) -> Skipped() end
            )
    end;
recheck_users(Result, _Classes, _Snapshot) ->
    Result.

%% Run `Fun` holding the locks of `Classes` and of every protocol they use, the
%% protocols found under the lock (`with_discovered/2`). `Fun` gets the keys held.
-spec with_recheck_locks([map()], [atom()], fun(([binary()]) -> T)) -> T.
with_recheck_locks(Classes, ClassAtoms, Fun) ->
    beamtalk_workspace_install_job:with_discovered(
        fun() ->
            beamtalk_repl_loader_support:class_lock_keys(Classes) ++ used_protocols(ClassAtoms)
        end,
        Fun
    ).

%% The recheck itself, its locks held (`with_recheck_locks/3`).
-spec recheck_users_locked(R, [atom()], #{binary() => string()}) -> R.
recheck_users_locked(Result, ClassAtoms, Snapshot) ->
    Changed = changed_protocols(ClassAtoms, Snapshot),
    case Changed of
        [] ->
            Result;
        _ ->
            Users = protocol_users(ClassAtoms),
            case recompile_users(Users, Changed, protocol_snapshot(), Snapshot) of
                ok ->
                    ok;
                {error, Failure} ->
                    report_recheck_warning(
                        recheck_failure_warning(Users, Changed, Failure),
                        Users,
                        Changed,
                        #{error => Failure}
                    )
            end,
            Result
    end.

%% A recheck skipped for a busy lock (BT-5841): when a protocol the classes use
%% changed since `Snapshot`, compared without the locks, the classes may not
%% have its current provisions. Log it and put it on the load's reply, as a
%% failed recheck is (BT-5776). Silent when nothing changed.
-spec warn_recheck_skipped([atom()], #{binary() => string()}) -> ok.
warn_recheck_skipped(ClassAtoms, Snapshot) ->
    case changed_protocols(ClassAtoms, Snapshot) of
        [] ->
            ok;
        Changed ->
            Users = protocol_users(ClassAtoms),
            Warning = iolist_to_binary([
                <<"Loaded, but ">>,
                class_names(Users),
                <<" may not have the current provisions of ">>,
                class_names(Changed),
                <<
                    ": the protocol was reloaded while the load compiled, and another edit held "
                    "a lock the check needs.\nReload the classes (`ClassName reload`) to be sure."
                >>
            ]),
            report_recheck_warning(Warning, Users, Changed, #{})
    end.

%% A recheck that held its locks but was stopped by a busy error raised past the
%% install (BT-5847): it may have recompiled some of the classes, so say so.
-spec warn_recheck_interrupted([atom()], term()) -> ok.
warn_recheck_interrupted(ClassAtoms, Busy) ->
    Users = protocol_users(ClassAtoms),
    Protocols = used_protocols(ClassAtoms),
    Warning = iolist_to_binary([
        <<"Loaded, but the check of ">>,
        class_names(Users),
        <<" against the reloaded protocol ">>,
        class_names(Protocols),
        <<
            " was interrupted (another edit held a lock), so they may not all have the same "
            "provisions.\nReload the classes (`ClassName reload`) to be sure."
        >>
    ]),
    report_recheck_warning(Warning, Users, Protocols, #{error => Busy}).

%% Log a recheck warning and put it on the load's reply too (BT-5776). The load
%% answers its own result, so the warning rides the reply-warning queue of the
%% process that ran it: an eval's reply, or the session's
%% `load-source`/`load-project` reply.
-spec report_recheck_warning(binary(), [atom()], [atom()], map()) -> ok.
report_recheck_warning(Warning, Users, Protocols, Meta) ->
    ?LOG_WARNING(
        "Class load: ~ts",
        [Warning],
        Meta#{domain => [beamtalk, runtime], users => Users, protocols => Protocols}
    ),
    beamtalk_refactor_support:note_changelog_result({warning, Warning}).

%% The classes of `ClassAtoms` that use a protocol.
-spec protocol_users([atom()]) -> [atom()].
protocol_users(ClassAtoms) ->
    [C || C <- ClassAtoms, beamtalk_protocol_registry:used_protocols(C) =/= []].

%% `A, B, C` for a warning.
-spec class_names([atom()]) -> iolist().
class_names(Atoms) ->
    lists:join(<<", ">>, [atom_to_binary(A, utf8) || A <- Atoms]).

%% The protocols any of `ClassAtoms` uses whose source differs from `Snapshot`.
-spec changed_protocols([atom()], #{binary() => string()}) -> [atom()].
changed_protocols(ClassAtoms, Snapshot) ->
    Current = protocol_snapshot(),
    [
        P
     || P <- used_protocols(ClassAtoms),
        maps:get(atom_to_binary(P, utf8), Snapshot, undefined) =/=
            maps:get(atom_to_binary(P, utf8), Current, undefined)
    ].

%% The protocols any of `ClassAtoms` uses, sorted.
-spec used_protocols([atom()]) -> [atom()].
used_protocols(ClassAtoms) ->
    lists:usort(lists:flatmap(fun beamtalk_protocol_registry:used_protocols/1, ClassAtoms)).

%% Recompile `Users` from their stored sources against `ProtocolSources` and
%% install them: the fan-out's two stages for users of `ProtocolAtoms`.
%% A user with no stored source keeps its code, as in the fan-out.
%%
%% All or none (BT-5749): when one user's install fails, the users already
%% installed, and the one that failed, are recompiled against `Snapshot`, the
%% protocol sources the load compiled against, and installed again
%% (`rollback_fanout_installs/3`, as a protocol reload's fan-out does). So
%% every user keeps the provisions it loaded with, rather than some moving to
%% the reloaded protocol and the rest not.
-spec recompile_users([atom()], [atom()], #{binary() => string()}, #{binary() => string()}) ->
    ok | {error, recheck_failure()}.
recompile_users(Users, ProtocolAtoms, ProtocolSources, Snapshot) ->
    {Targets, Skipped} = partition_by_stored_source(Users),
    warn_skipped_fanout_users(ProtocolAtoms, Skipped),
    Opts = #{protocol_source_paths => beamtalk_workspace_meta:all_protocol_source_paths()},
    case compile_fanout_users(Targets, ProtocolSources, Opts) of
        {ok, Compiled} ->
            case install_fanout_users(Compiled, []) of
                {ok, _} ->
                    ok;
                {error, Who, Reason, InstalledRev} ->
                    OldSources = loaded_protocol_sources(ProtocolAtoms, Snapshot),
                    NotRolledBack = rollback_fanout_installs(
                        InstalledRev, OldSources, class_load_recheck
                    ),
                    %% A protocol `Snapshot` did not hold has no old source, so
                    %% the rollback recompiles its users against its current
                    %% one: they do not keep what they loaded with (BT-5840).
                    Unrestored =
                        case lists:member(undefined, maps:values(OldSources)) of
                            true -> lists:usort([C || {C, _, _} <- InstalledRev]);
                            false -> NotRolledBack
                        end,
                    {error, {install, Who, Reason, Unrestored}}
            end;
        {error, Failures} ->
            {error, {compile, Failures}}
    end.

%% The user-visible warning for a recheck whose recompile failed (BT-5776):
%% which classes kept which protocols' old provisions, and why. The load itself
%% succeeded, so this says so rather than reusing the protocol reload's
%% "nothing was loaded" error text. A class whose rollback failed after a
%% failed install may run the reloaded provisions, so it is named apart
%% (BT-5840).
-spec recheck_failure_warning([atom()], [atom()], recheck_failure()) -> binary().
recheck_failure_warning(Users, ProtocolAtoms, Failure) ->
    Names = fun class_names/1,
    {Why, Failures, Unrestored} =
        case Failure of
            {compile, CompileFailures} ->
                {<<"not every class compiles against it">>, CompileFailures, []};
            {install, Who, Reason, NotRolledBack} ->
                {<<"installing a class against it failed">>, [{Who, Reason}], NotRolledBack}
        end,
    Kept =
        case Users -- Unrestored of
            [] ->
                [];
            KeptUsers ->
                [Names(KeptUsers), <<" kept the old provisions of ">>, Names(ProtocolAtoms)]
        end,
    Mixed =
        case Unrestored of
            [] ->
                [];
            _ ->
                [
                    [<<"; ">> || Kept =/= []],
                    Names(Unrestored),
                    <<" could not be rolled back and may run the reloaded provisions of ">>,
                    Names(ProtocolAtoms)
                ]
        end,
    iolist_to_binary([
        <<"Loaded, but ">>,
        Kept,
        Mixed,
        <<": the protocol was reloaded while the load compiled, and ">>,
        Why,
        <<":\n">>,
        lists:join(<<"\n">>, [format_fanout_failure(C, R) || {C, R} <- Failures]),
        <<"\nResolve the clash, then reload the classes (`ClassName reload`) or the protocol.">>
    ]).

%% The sources `Snapshot` held for `ProtocolAtoms`, in the form
%% `rollback_fanout_installs/3` takes. A protocol `Snapshot` did not hold has
%% no source to roll back to, so its users stay on its current source: that is
%% logged, since then they do not keep what they loaded with.
-spec loaded_protocol_sources([atom()], #{binary() => string()}) ->
    #{binary() => string() | undefined}.
loaded_protocol_sources(ProtocolAtoms, Snapshot) ->
    Sources = maps:from_list([
        {Bin, maps:get(Bin, Snapshot, undefined)}
     || P <- ProtocolAtoms, Bin <- [atom_to_binary(P, utf8)]
    ]),
    case [Bin || {Bin, undefined} <- maps:to_list(Sources)] of
        [] ->
            ok;
        Untracked ->
            ?LOG_ERROR(
                "Class load: cannot roll back users of ~p to the provisions they loaded "
                "with; those protocols had no tracked source when the load compiled",
                [Untracked],
                #{domain => [beamtalk, runtime], protocols => Untracked}
            )
    end,
    Sources.

%% Run `Fun` holding the edit locks of protocols `ProtocolKeys` and of every
%% user of `ProtocolAtoms`, the users found under the lock
%% (`beamtalk_workspace_class_lock:with_discovered/2`).
%% Each user is locked with the other classes of its module, which its reload
%% replaces too. `Fun` gets the keys held.
-spec with_protocol_and_users([binary()], [atom()], fun(([binary()]) -> T)) -> T.
with_protocol_and_users(ProtocolKeys, ProtocolAtoms, Fun) ->
    beamtalk_workspace_install_job:with_discovered(
        fun() ->
            {TargetAtoms, _Skipped} = discover_fanout_targets(ProtocolAtoms),
            ProtocolKeys ++
                lists:flatmap(fun beamtalk_repl_loader_support:module_class_keys/1, TargetAtoms)
        end,
        Fun
    ).

%% The fan-out targets among the users whose locks are held: a user that
%% appeared after the keys were settled is not reloaded unlocked.
-spec held_fanout_targets([atom()], [binary()]) -> {[atom()], [binary()]}.
held_fanout_targets(ProtocolAtoms, Held) ->
    {TargetAtoms, Skipped} = discover_fanout_targets(ProtocolAtoms),
    {
        [T || T <- TargetAtoms, lists:member(beamtalk_workspace_edit_executor:key(T), Held)],
        Skipped
    }.

%% `with_protocol_and_users/3` for one protocol by name: an edit of its source
%% (`P >> sel =>`, `P removeSelector:`) reads the source and fans out under
%% the same locks. These are edit entry points: when the locks cannot be taken
%% in order (a caller already holding a class lock gets `with_available/2`
%% semantics, which raise rather than wait), the edit answers `{error,
%% class_busy_error(Key)}` rather than letting a raw `{class_lock_busy, Key}`
%% escape (BT-5775). A busy error raised inside `Fun` propagates unchanged
%% (`beamtalk_repl_loader_support:answer_lock_refusal/3`); the fan-out reload
%% `Fun` may run answers its own lock refusal as `{error, class_busy_error(Key)}`
%% (BT-5789).
-spec with_protocol_locked(binary(), fun(() -> T)) -> T | {error, #beamtalk_error{}}.
with_protocol_locked(ProtocolBin, Fun) ->
    ProtocolAtoms =
        case beamtalk_repl_errors:safe_to_existing_atom(ProtocolBin) of
            {ok, Atom} -> [Atom];
            _ -> []
        end,
    %% BT-5954: one edit of the single writer (ADR 0157 A2), in an install job.
    run_protocol_edit(
        [ProtocolBin],
        fun() ->
            beamtalk_repl_loader_support:answer_lock_refusal(
                fun(Locked) ->
                    with_protocol_and_users(
                        [ProtocolBin], ProtocolAtoms, fun(_Held) -> Locked() end
                    )
                end,
                Fun,
                fun(Busy) -> {error, Busy} end
            )
        end,
        fun(Refusal) -> {error, Refusal} end
    ).

%% One protocol edit as one edit of the single writer (ADR 0157 A2, BT-5954):
%% queued behind earlier edits and run in an install job (A1) with its journal.
%% `Fun` takes the keyed class locks itself, the exclusion against the entry
%% points not yet on the executor (rename, `removeFromSystem`, `ClassBuilder`).
%% `OnRefused` answers a refusal where nothing ran.
-spec run_protocol_edit([binary()], fun(() -> T), fun((#beamtalk_error{}) -> T)) -> T.
run_protocol_edit(Keys, Fun, OnRefused) ->
    case beamtalk_workspace_edit_executor:run(#{keys => Keys}, fun(_Ctx) -> Fun() end) of
        {ok, Result} -> Result;
        {error, Refusal} -> OnRefused(Refusal)
    end.

-spec fanout_users(
    {ok, protocol_definition, map()}, string(), string(), map(), [atom()], [atom()], [binary()]
) -> {ok, [map()]} | {error, #beamtalk_error{}}.
fanout_users(
    ProtocolResult, Path, Source, BatchOpts, ProtocolAtoms, TargetAtoms, SkippedNameBins
) ->
    %% This reload's own protocol(s) map to their fresh (not-yet-
    %% installed) `Source` — merged OVER the ambient, possibly-stale
    %% `all_protocol_sources/0` snapshot (still tracking the OLD
    %% source for this same name until stage 2 installs the new
    %% one) so a fan-out user using more than one protocol still
    %% resolves every OTHER one it needs, not just the one being
    %% reloaded — see `with_ambient_protocol_sources/1`'s doc.
    ProtocolSources = maps:merge(
        beamtalk_workspace_meta:all_protocol_sources(),
        build_protocol_sources_map(ProtocolAtoms, Source)
    ),
    %% BT-4828: this reload's protocol(s) live at `Path`; every other
    %% tracked protocol keeps the path it was loaded from.
    ProtocolSourcePaths = maps:merge(
        beamtalk_workspace_meta:all_protocol_source_paths(),
        maps:from_list([
            {atom_to_binary(ProtocolAtom, utf8), Path}
         || ProtocolAtom <- ProtocolAtoms
        ])
    ),
    FanoutOpts = BatchOpts#{protocol_source_paths => ProtocolSourcePaths},
    warn_skipped_fanout_users(ProtocolAtoms, SkippedNameBins),
    case compile_fanout_users(TargetAtoms, ProtocolSources, FanoutOpts) of
        {ok, CompiledUsers} ->
            install_protocol_fanout(ProtocolResult, Path, Source, CompiledUsers);
        {error, Failures} ->
            {error, protocol_reload_rejected_error(ProtocolAtoms, Failures)}
    end.

%% This file's own protocol names, as existing atoms — `compile_reload_source/4`
%% only reaches this point after the compiler itself accepted these as valid
%% protocol names, and a RELOAD (as opposed to a first-ever load) means each
%% one was already registered by an earlier load, so the atom already exists.
-spec protocol_atoms_from_info(map()) -> [atom()].
protocol_atoms_from_info(#{protocols := ProtocolNameBins}) ->
    lists:filtermap(
        fun(NameBin) ->
            beamtalk_repl_loader_support:safe_atom_result(
                beamtalk_repl_errors:safe_to_existing_atom(NameBin)
            )
        end,
        ProtocolNameBins
    ).

%% Every loaded user of any of `ProtocolAtoms`, partitioned into
%% `{TargetAtoms, SkippedNameBins}` — a target has a `beamtalk_workspace_meta`
%% tracked source to recompile from; a skip does not (no backing file, or a
%% class the workspace never tracked source for at all). `lists:usort/1`
%% both de-duplicates a class using more than one of this file's protocols
%% and gives a deterministic (alphabetical) install order.
-spec discover_fanout_targets([atom()]) -> {[atom()], [binary()]}.
discover_fanout_targets(ProtocolAtoms) ->
    partition_by_stored_source(
        lists:usort(lists:flatmap(fun beamtalk_protocol_registry:users_of/1, ProtocolAtoms))
    ).

%% `UserAtoms` split into those with a `beamtalk_workspace_meta` tracked
%% source (recompilable) and the names of those without, order kept.
-spec partition_by_stored_source([atom()]) -> {[atom()], [binary()]}.
partition_by_stored_source(UserAtoms) ->
    {TargetsRev, SkippedRev} = lists:foldl(
        fun(ClassAtom, {TargetsAcc, SkippedAcc}) ->
            ClassNameBin = beamtalk_repl_loader_support:normalize_class_source_key(ClassAtom),
            case beamtalk_workspace_meta:get_class_source(ClassNameBin) of
                undefined -> {TargetsAcc, [ClassNameBin | SkippedAcc]};
                _Source -> {[ClassAtom | TargetsAcc], SkippedAcc}
            end
        end,
        {[], []},
        UserAtoms
    ),
    {lists:reverse(TargetsRev), lists:reverse(SkippedRev)}.

%% `protocol_sources` context (ADR 0127 §10a) for every fanned-out user's own
%% recompile: this file's protocol name(s) mapped to its own just-compiled
%% `Source` text, so `uses:` flattening sees the NEW provisions rather than
%% nothing. Every protocol this one file defines maps to the SAME source
%% text (a file may define more than one protocol) — `compile.rs`'s decode
%% side re-parses each entry and only keeps the definition matching its own
%% key, so an entry irrelevant to a given user's `uses:` line is simply
%% never matched, not a correctness risk.
-spec build_protocol_sources_map([atom()], string()) -> #{binary() => binary()}.
build_protocol_sources_map(ProtocolAtoms, Source) ->
    SourceBin = unicode:characters_to_binary(Source),
    maps:from_list([
        {atom_to_binary(ProtocolAtom, utf8), SourceBin}
     || ProtocolAtom <- ProtocolAtoms
    ]).

%% Best-effort warning for every fan-out user this reload will leave on its
%% old code because it has no workspace-tracked source (ADR 0127 §11's "users
%% without workspace source keep their old code" allowance). Never fails the
%% reload — a class with no source to recompile from was ALREADY going to
%% keep running its old (still perfectly valid) code either way.
-spec warn_skipped_fanout_users([atom()], [binary()]) -> ok.
warn_skipped_fanout_users(_ProtocolAtoms, []) ->
    ok;
warn_skipped_fanout_users(ProtocolAtoms, SkippedNameBins) ->
    ?LOG_WARNING(
        "Protocol reload: ~p user(s) of ~p have no workspace-tracked source and keep their old code",
        [length(SkippedNameBins), ProtocolAtoms],
        #{
            domain => [beamtalk, runtime],
            skipped_users => SkippedNameBins,
            protocols => ProtocolAtoms
        }
    ).

%% Stage 1: compile (never install) every fan-out target from its own
%% tracked source, with `protocol_sources` context. All-or-nothing — a
%% single user's compile failure rejects the whole batch, mirroring
%% `validate_rewrite_groups/1`'s identical shape for the multi-site rewrite
%% protocol. `BatchOpts` is the `load_project` batch's compile option (or
%% `#{}`), merged into every recompile — see `reload_class_file/3`.
-spec compile_fanout_users([atom()], #{binary() => binary()}, map()) ->
    {ok, [{atom(), string(), term()}]} | {error, [{atom(), term()}]}.
compile_fanout_users(TargetAtoms, ProtocolSources, BatchOpts) ->
    Results = [
        {ClassAtom, compile_fanout_user(ClassAtom, ProtocolSources, BatchOpts)}
     || ClassAtom <- TargetAtoms
    ],
    case [{ClassAtom, Reason} || {ClassAtom, {_Path, {error, Reason}}} <- Results] of
        [] -> {ok, [{ClassAtom, Path, Compiled} || {ClassAtom, {Path, Compiled}} <- Results]};
        Failures -> {error, Failures}
    end.

%% Recompile one fan-out target from its OWN tracked source (never the just-
%% edited protocol's) — the class's own body did not change; only what its
%% `uses:` line flattens in did.
-spec compile_fanout_user(atom(), #{binary() => binary()}, map()) ->
    {string(), {ok, compiled, binary(), [map()], atom()} | {error, term()}}.
compile_fanout_user(ClassAtom, ProtocolSources, BatchOpts) ->
    ClassNameBin = beamtalk_repl_loader_support:normalize_class_source_key(ClassAtom),
    %% Present by construction: `discover_fanout_targets/1` only lists a
    %% class here after confirming `get_class_source/1` returns a value.
    Source = beamtalk_workspace_meta:get_class_source(ClassNameBin),
    SourceFileBin = beamtalk_repl_loader_changelog_entries:class_source_file(ClassNameBin),
    Path =
        case SourceFileBin of
            nil -> "";
            _ -> binary_to_list(SourceFileBin)
        end,
    PrebuiltIndexes = maps:merge(
        beamtalk_repl_compiler:build_class_indexes(),
        BatchOpts#{protocol_sources => ProtocolSources}
    ),
    Compiled = beamtalk_repl_loader_reload:compile_reload_source_by_path(
        Source, Path, ClassAtom, PrebuiltIndexes
    ),
    {Path, Compiled}.

%% Stage 2: install the protocol, then every already-compiled fan-out user,
%% in order — rolling every module this call installed back to its previous
%% code if any install fails partway through. See `reload_protocol_fanout/3`'s
%% own doc for the full contract.
%%
%% "Previous binary" here means recompiled-and-reinstalled from the
%% previously-tracked SOURCE, not a cached raw BEAM binary —
%% `code:get_object_code/1` (the obvious candidate) only finds a module via
%% the code-path SEARCH mechanism, which a Beamtalk class's dynamically
%% `code:load_binary/3`-installed module was never placed on; it reliably
%% returns `error` for every class this REPL ever loads. Recompiling from
%% `beamtalk_workspace_meta`'s already-tracked previous source (the same
%% source of truth `class_source_unchanged/1` already trusts elsewhere in
%% this module) is the mechanism that actually works here, and produces the
%% exact same observable code the module had before this reload — since
%% nothing about a user's own `.bt` text changes in a protocol reload, only
%% what its `uses:` line flattens in, "recompile the user against the OLD
%% protocol source" and "restore the user's previous binary" are the same
%% operation.
-spec install_protocol_fanout(
    {ok, protocol_definition, map()}, string(), string(), [{atom(), string(), term()}]
) -> {ok, [map()]} | {error, #beamtalk_error{}}.
install_protocol_fanout(
    {ok, protocol_definition, ProtocolInfo} = ProtocolResult, Path, Source, CompiledUsers
) ->
    #{protocols := ProtocolNameBins} = ProtocolInfo,
    %% Snapshot BEFORE install — `track_protocol_source/2` below overwrites
    %% these the moment the new protocol module goes live.
    OldProtocolSources = maps:from_list([
        {NameBin, beamtalk_workspace_meta:get_protocol_source(NameBin)}
     || NameBin <- ProtocolNameBins
    ]),
    %% A remote call into `beamtalk_repl_loader_reload` (where
    %% `install_reload_result/2` lives) so this install can be intercepted by `meck` — see
    %% `beamtalk_repl_loader_tests.erl`'s
    %% `t_protocol_reload_rollback_merges_ambient_protocol_sources`.
    %% Once the NEW protocol module is live, this reload's own edit becomes the
    %% tracked source for any LATER cross-file `uses:` — see
    %% `track_protocol_source/2`'s doc. The install journal tracks it with the
    %% load (ADR 0157 A1b).
    case
        beamtalk_repl_loader_reload:install_reload_result(
            {with_source, Source, ProtocolResult}, Path
        )
    of
        {error, Reason} ->
            {error, protocol_reload_install_failed_error(protocol, Reason)};
        {ok, ProtocolClassNames} ->
            ProtocolInstalled = {protocol, Path, ProtocolClassNames},
            case install_fanout_users(CompiledUsers, [ProtocolInstalled]) of
                {ok, InstalledRev} ->
                    AllClassNames = lists:flatmap(
                        fun({_Who, _Path2, ClassNames}) -> ClassNames end,
                        lists:reverse(InstalledRev)
                    ),
                    {ok, AllClassNames};
                {error, FailedWho, Reason, InstalledRev} ->
                    _ = rollback_fanout_installs(
                        InstalledRev, OldProtocolSources, protocol_reload
                    ),
                    {error, protocol_reload_install_failed_error(FailedWho, Reason)}
            end
    end.

%% Which edit a rollback undoes, for its log line.
-type rollback_context() :: protocol_reload | class_load_recheck.

-spec install_fanout_users([{atom(), string(), term()}], [tuple()]) ->
    {ok, [tuple()]} | {error, atom(), term(), [tuple()]}.
install_fanout_users([], InstalledRev) ->
    {ok, InstalledRev};
install_fanout_users(
    [{ClassAtom, Path, {ok, compiled, Binary, ClassNames, ModuleName}} | Rest], InstalledRev
) ->
    %% Remote call into the loader — see `install_protocol_fanout/4`'s own call for why.
    %% An install that raises (a busy class lock, say) is a failed install too,
    %% so the users already installed are rolled back (BT-5749, BT-5847)
    %% rather than left split across the two protocol versions.
    case
        try
            beamtalk_repl_loader_reload:install_reload_result(
                {ok, compiled, Binary, ClassNames, ModuleName}, Path
            )
        catch
            error:Raised -> {error, Raised}
        end
    of
        {ok, InstalledClassNames} ->
            Installed = {ClassAtom, Path, InstalledClassNames},
            install_fanout_users(Rest, [Installed | InstalledRev]);
        {error, Reason} ->
            %% The failed user is rolled back too (BT-5749): its install can
            %% fail after its module loaded (activation), leaving it on the
            %% new code. Rolling back one that never loaded reinstalls the code
            %% it already runs.
            {error, ClassAtom, Reason, [{ClassAtom, Path, []} | InstalledRev]}
    end.

%% Roll back every module in `InstalledRev` (oldest-installed last, since
%% each was prepended as it installed), most-recently-installed first — an
%% arbitrary but deterministic choice, since these installs are independent
%% modules with no ordering dependency on one another once each is captured.
%% Answers the classes (or `protocol`) whose rollback failed and that may stay
%% on the code just installed (BT-5840), sorted, each once.
-spec rollback_fanout_installs(
    [tuple()], #{binary() => string() | undefined}, rollback_context()
) -> [protocol | atom()].
rollback_fanout_installs(InstalledRev, OldProtocolSources, Context) ->
    lists:usort([
        Who
     || Installed <- InstalledRev,
        {not_restored, Who} <- [rollback_one_install(Installed, OldProtocolSources, Context)]
    ]).

%% Roll the just-installed protocol module back to whichever of its
%% (possibly several) protocol names had a previously-tracked source. A name
%% with `undefined` (this reload was its first-ever load) has no "before"
%% state to restore — left on the code this call just installed, same
%% accepted-limitation shape this module's other rollback paths already
%% document for a first-ever install.
-spec rollback_one_install(tuple(), #{binary() => string() | undefined}, rollback_context()) ->
    ok | {not_restored, protocol | atom()}.
rollback_one_install({protocol, Path, _ClassNames}, OldProtocolSources, Context) ->
    Results = lists:map(
        fun
            ({_NameBin, undefined}) ->
                ok;
            ({_NameBin, OldSource}) ->
                case
                    beamtalk_repl_loader_reload:compile_reload_source_by_path(
                        OldSource, Path, undefined
                    )
                of
                    {ok, protocol_definition, OldProtocolInfo} ->
                        case
                            beamtalk_repl_loader_reload:install_reload_result(
                                {with_source, OldSource,
                                    {ok, protocol_definition, OldProtocolInfo}},
                                Path
                            )
                        of
                            {ok, _} ->
                                ok;
                            {error, Reason} ->
                                log_rollback_failure(protocol, Reason, Context)
                        end;
                    {error, Reason} ->
                        log_rollback_failure(protocol, Reason, Context)
                end
        end,
        maps:to_list(OldProtocolSources)
    ),
    case lists:member({not_restored, protocol}, Results) of
        true -> {not_restored, protocol};
        false -> ok
    end;
rollback_one_install({ClassAtom, Path, _ClassNames}, OldProtocolSources, Context) ->
    ClassNameBin = beamtalk_repl_loader_support:normalize_class_source_key(ClassAtom),
    case beamtalk_workspace_meta:get_class_source(ClassNameBin) of
        undefined ->
            %% Source vanished from tracking mid-batch (a concurrent
            %% `removeFromSystem`) — nothing sound to recompile from, so it is
            %% not restored (BT-5840); leave
            %% the just-installed module as-is, same "no before state"
            %% shape as an `undefined` protocol source above.
            {not_restored, ClassAtom};
        UserSource ->
            %% Merge over the ambient snapshot the same way the forward-compile
            %% path (`reload_protocol_fanout/3`) does — `OldProtocolSources`
            %% only carries the name(s) *this reloaded file* defines, so a
            %% user `uses:`ing a second, unrelated protocol would otherwise
            %% fail this rollback recompile with an "unknown protocol"
            %% diagnostic, leaving it stuck on its new (post-reload) code
            %% while its siblings correctly roll back — exactly the
            %% half-applied state the two-stage design exists to prevent.
            PrebuiltIndexes = maps:merge(
                beamtalk_repl_compiler:build_class_indexes(),
                #{
                    protocol_sources => maps:merge(
                        beamtalk_workspace_meta:all_protocol_sources(),
                        filter_defined(OldProtocolSources)
                    ),
                    %% As the forward compile passes them, so a cross-file
                    %% protocol's methods keep its own file (BT-4828).
                    protocol_source_paths => beamtalk_workspace_meta:all_protocol_source_paths()
                }
            ),
            case
                beamtalk_repl_loader_reload:compile_reload_source_by_path(
                    UserSource, Path, ClassAtom, PrebuiltIndexes
                )
            of
                {ok, compiled, Binary, ClassNames2, ModuleName2} ->
                    case
                        beamtalk_repl_loader_reload:install_reload_result(
                            {ok, compiled, Binary, ClassNames2, ModuleName2}, Path
                        )
                    of
                        {ok, _} -> ok;
                        {error, Reason} -> log_rollback_failure(ClassAtom, Reason, Context)
                    end;
                {error, Reason} ->
                    log_rollback_failure(ClassAtom, Reason, Context)
            end
    end.

%% Drop `undefined` entries (a protocol never tracked before this reload)
%% before handing a source map to a compile's `protocol_sources` option,
%% which expects only real source text per entry.
-spec filter_defined(#{binary() => string() | undefined}) -> #{binary() => binary()}.
filter_defined(Sources) ->
    maps:from_list([
        {NameBin, unicode:characters_to_binary(Source)}
     || {NameBin, Source} <- maps:to_list(Sources), Source =/= undefined
    ]).

%% Best-effort logging for a rollback step that itself failed — see
%% `rollback_signature_generation/4`'s identical "a rollback failure must
%% never surface as the user-visible error" contract elsewhere in this
%% module. `Who` is left on whatever code this reload most recently
%% installed for it; a further-degraded image from here is the same accepted
%% residual this module's other rollback paths already carry.
-spec log_rollback_failure(protocol | atom(), term(), rollback_context()) ->
    {not_restored, protocol | atom()}.
log_rollback_failure(Who, Reason, Context) ->
    What =
        case Context of
            protocol_reload -> "a protocol reload's";
            class_load_recheck -> "a class load's protocol re-check"
        end,
    ?LOG_ERROR(
        "Failed to roll back ~p to its previous source after ~ts partial install failure",
        [Who, What],
        #{domain => [beamtalk, runtime], who => Who, reason => Reason, context => Context}
    ),
    {not_restored, Who}.

%% Structured refusal for reloading a stdlib protocol file — mirrors
%% `beamtalk_repl_eval:stdlib_method_read_only_error/2`'s class-level
%% message/hint shape for the same reason (built-in protocols ship with the
%% standard library; edit them in the source tree and rebuild).
-spec stdlib_protocol_reload_read_only_error(map()) -> #beamtalk_error{}.
stdlib_protocol_reload_read_only_error(#{protocols := ProtocolNameBins}) ->
    NamesBin = iolist_to_binary(lists:join(<<", ">>, ProtocolNameBins)),
    %% `Class` here is nominal only (`beamtalk_error:new/2` requires an
    %% atom) — a protocol reload has no single class this error is "about"
    %% the way a method patch is about the class it targets, so the atom
    %% chosen carries no further meaning beyond satisfying the API.
    Err0 = beamtalk_error:new(runtime_error, 'Protocol'),
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([
            <<"Cannot reload stdlib protocol '">>,
            NamesBin,
            <<"': built-in protocols are read-only in the workspace">>
        ])
    ),
    beamtalk_error:with_hint(
        Err1,
        <<"Built-in (stdlib) protocols ship with the standard library; edit them in the Beamtalk source tree and rebuild, not from the workspace.">>
    ).

%% Structured rejection for a stage-1 compile failure in the fan-out: names
%% every failing user with its own diagnostic, so a rejected reload's error
%% message satisfies the ADR's "report every failing user with its
%% diagnostic and fix" requirement directly, without the caller needing to
%% unpack a raw `Failures` list itself.
-spec protocol_reload_rejected_error([atom()], [{atom(), term()}]) -> #beamtalk_error{}.
protocol_reload_rejected_error(ProtocolAtoms, Failures) ->
    ProtocolNamesBin = iolist_to_binary(
        lists:join(<<", ">>, [atom_to_binary(P, utf8) || P <- ProtocolAtoms])
    ),
    FailureLines = [format_fanout_failure(ClassAtom, Reason) || {ClassAtom, Reason} <- Failures],
    Err0 = beamtalk_error:new(runtime_error, 'Protocol'),
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([
            <<"Protocol reload rejected for '">>,
            ProtocolNamesBin,
            <<"': ">>,
            integer_to_binary(length(Failures)),
            <<" user(s) failed to recompile; nothing was loaded:\n">>,
            lists:join(<<"\n">>, FailureLines)
        ])
    ),
    beamtalk_error:with_hint(
        Err1,
        <<"Fix every listed user's compile error and reload the protocol again; none of this edit's classes were installed.">>
    ).

-spec format_fanout_failure(atom(), term()) -> binary().
format_fanout_failure(ClassAtom, Reason) ->
    #beamtalk_error{message = TaggedMsg} = beamtalk_repl_errors:ensure_structured_error(
        Reason
    ),
    Msg = beamtalk_text:to_binary(TaggedMsg),
    iolist_to_binary([<<"  - ">>, atom_to_binary(ClassAtom, utf8), <<": ">>, Msg]).

%% Structured failure for a (rare) stage-2 install failure — `Who` is either
%% `protocol` or the failing user's class name atom.
-spec protocol_reload_install_failed_error(protocol | atom(), term()) -> #beamtalk_error{}.
protocol_reload_install_failed_error(Who, Reason) ->
    WhoBin =
        case Who of
            protocol -> <<"the protocol module">>;
            ClassAtom -> atom_to_binary(ClassAtom, utf8)
        end,
    #beamtalk_error{message = TaggedReason} = beamtalk_repl_errors:ensure_structured_error(
        Reason
    ),
    ReasonMsg = beamtalk_text:to_binary(TaggedReason),
    Err0 = beamtalk_error:new(runtime_error, 'Protocol'),
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([
            <<"Protocol reload failed while installing ">>,
            WhoBin,
            <<": ">>,
            ReasonMsg,
            <<"; every module this reload already installed was rolled back to its previous code.">>
        ])
    ),
    beamtalk_error:with_hint(
        Err1,
        <<"This is unexpected; every failing module already compiled successfully. Please retry; if it persists, file a bug.">>
    ).

%%% ----------------------------------------------------------------------------
%%% Live protocol patching (ADR 0127 §11, BT-3630)
%%% ----------------------------------------------------------------------------

-doc """
True iff `NameBin` names a registered protocol (ADR 0068/0127) — the routing
test `reload_method_definition/4`, `install_method/9` and `remove_method/3`
share to send a protocol target through the two-stage protocol edit below
instead of the class recompile path. Uses `safe_to_existing_atom/1`, so an
arbitrary user-typed name never mints an atom.
""".
-spec is_protocol_name(binary()) -> boolean().
is_protocol_name(NameBin) when is_binary(NameBin) ->
    case beamtalk_repl_errors:safe_to_existing_atom(NameBin) of
        {ok, Name} -> beamtalk_protocol_registry:is_protocol(Name);
        {error, _} -> false
    end.

-doc """
Live-patch one provision of protocol `ProtocolBin` (`P >> sel => …` at the REPL,
IDE save, MCP `save_method`) — ADR 0127 §11.

Adds `MethodSource` as a provision of the protocol's tracked source, or
replaces the same-selector one, then runs the WHOLE edited source through
`apply_protocol_edit/5`: the same two-stage compile-everything-then-install
fan-out a protocol file reload uses (`reload_protocol_fanout/3`), so a patch a
user cannot accept (a conflict, an unmet requirement, a self-send outside the
required/provided set) is rejected as a whole and nothing changes. On success
it is recorded in the ChangeLog against the PROTOCOL (`class` = the protocol
name, resolved to the protocol's file — never a user class's file) so
`Workspace flush` splices it into the protocol file (ADR 0113).

Refuses stdlib protocols (read-only, like stdlib classes), class-side
provisions (not supported in v1, ADR 0127 §13), and a protocol with no tracked
source (defined inline at the REPL rather than loaded from a file).
""".
-spec patch_protocol_provision(
    binary(),
    binary(),
    binary(),
    map(),
    [beamtalk_repl_protocol:warning()],
    beamtalk_repl_state:state()
) ->
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
patch_protocol_provision(ProtocolBin, SelectorBin, MethodSource0, Opts, Warnings, State) ->
    %% `compile:source:' / MCP `save_method' pass a bare body; the edit below
    %% splices the text into the protocol file and the ChangeLog records it, so
    %% both need the complete `selector => ...' definition. The compiler owns
    %% that rule (BT-4911) — a full definition comes back unchanged.
    case beamtalk_compiler:complete_method_source(MethodSource0, SelectorBin) of
        {ok, MethodSource} ->
            patch_protocol_provision_headed(
                ProtocolBin, SelectorBin, MethodSource, Opts, Warnings, State
            );
        {error, _Reason, Msg} ->
            {error, {compile_error, Msg}, <<>>, Warnings, State}
    end.

-spec patch_protocol_provision_headed(
    binary(),
    binary(),
    binary(),
    map(),
    [beamtalk_repl_protocol:warning()],
    beamtalk_repl_state:state()
) ->
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
patch_protocol_provision_headed(ProtocolBin, SelectorBin, MethodSource, Opts, Warnings, State) ->
    case patch_protocol_provision_edit(ProtocolBin, SelectorBin, MethodSource, Opts) of
        ok ->
            Intent = maps:get(intent, Opts, durable),
            %% BT-5805: absent an explicit author, the evaluating process's own.
            {DefaultAuthor, DefaultKind} = beamtalk_refactor_support:current_author_context(),
            ChangeLogWarning = ?ENTRIES:emit_change_entry(#{
                class_name => ProtocolBin,
                selector => SelectorBin,
                is_class_method => false,
                method_source => MethodSource,
                intent => Intent,
                author => maps:get(author, Opts, DefaultAuthor),
                author_kind => maps:get(author_kind, Opts, DefaultKind)
            }),
            beamtalk_repl_loader_methods:maybe_autoflush(Intent),
            Result = <<ProtocolBin/binary, ">>", SelectorBin/binary>>,
            {ok, Result, <<>>,
                Warnings ++ beamtalk_repl_loader_methods:changelog_warnings(ChangeLogWarning),
                State};
        {error, Reason} ->
            {error, Reason, <<>>, Warnings, State}
    end.

-spec patch_protocol_provision_edit(binary(), binary(), binary(), map()) -> ok | {error, term()}.
patch_protocol_provision_edit(ProtocolBin, SelectorBin, MethodSource, Opts) ->
    with_protocol_locked(ProtocolBin, fun() ->
        patch_protocol_provision_edit_locked(ProtocolBin, SelectorBin, MethodSource, Opts)
    end).

-spec patch_protocol_provision_edit_locked(binary(), binary(), binary(), map()) ->
    ok | {error, term()}.
patch_protocol_provision_edit_locked(ProtocolBin, SelectorBin, MethodSource, Opts) ->
    case maps:get(is_class_method, Opts, false) of
        true ->
            {error, protocol_class_side_provision_error(ProtocolBin, SelectorBin)};
        false ->
            case protocol_edit_target(ProtocolBin, SelectorBin, <<"recompile">>) of
                {error, _} = Err ->
                    Err;
                {ok, Path, Source} ->
                    case patched_protocol_source(Source, ProtocolBin, SelectorBin, MethodSource) of
                        {error, _} = Err ->
                            Err;
                        {ok, NewSource} ->
                            Captures = protocol_user_captures(ProtocolBin, fun(UserBin) ->
                                beamtalk_repl_loader_recheck:capture_signature_generation(#{
                                    class_name => UserBin,
                                    selector => SelectorBin,
                                    is_class_method => false,
                                    return_type => maps:get(return_type, Opts, <<"Dynamic">>),
                                    param_types => maps:get(param_types, Opts, [])
                                })
                            end),
                            apply_protocol_edit(
                                ProtocolBin, Path, NewSource, Captures, SelectorBin
                            )
                    end
            end
    end.

-doc """
Remove provision `SelectorBin` from protocol `ProtocolBin` (`P removeSelector:
#sel`, ADR 0112 / ADR 0127 §11) and re-expand every user through the two-stage
fan-out of `apply_protocol_edit/5`. Rejected — nothing changes — when a user can
no longer compile without it (e.g. it relied on the provision to satisfy
another protocol's requirement, §5). The caller (`removeSelector:`'s primitive)
records the `remove-method` ChangeLog entry, exactly as for a class method.
Only the instance side exists for provisions.
""".
-spec remove_protocol_provision(binary(), binary(), instance | class) ->
    {ok, binary()} | {error, term()}.
remove_protocol_provision(ProtocolBin, SelectorBin, class) ->
    {error, protocol_class_side_provision_error(ProtocolBin, SelectorBin)};
remove_protocol_provision(ProtocolBin, SelectorBin, instance) ->
    with_protocol_locked(ProtocolBin, fun() ->
        remove_protocol_provision_locked(ProtocolBin, SelectorBin)
    end).

-spec remove_protocol_provision_locked(binary(), binary()) -> {ok, binary()} | {error, term()}.
remove_protocol_provision_locked(ProtocolBin, SelectorBin) ->
    case protocol_edit_target(ProtocolBin, SelectorBin, <<"remove">>) of
        {error, _} = Err ->
            Err;
        {ok, Path, Source} ->
            SourceBin = unicode:characters_to_binary(Source),
            case
                beamtalk_compiler:resolve_method_span(
                    SourceBin, ProtocolBin, SelectorBin, instance
                )
            of
                {ok, Span, _Body} ->
                    NewSource = unicode:characters_to_list(
                        beamtalk_repl_loader_methods:splice_out_span(SourceBin, Span)
                    ),
                    Captures = protocol_user_captures(ProtocolBin, fun(UserBin) ->
                        beamtalk_repl_loader_methods:capture_signature_removal(
                            UserBin, SelectorBin, instance
                        )
                    end),
                    case apply_protocol_edit(ProtocolBin, Path, NewSource, Captures, SelectorBin) of
                        ok -> {ok, ProtocolBin};
                        {error, _} = Err -> Err
                    end;
                {error, Reason, Msg} ->
                    {error, {method_span_unresolved, Reason, Msg}}
            end
    end.

%% The protocol's tracked source + file path, or the structured refusal. `Verb`
%% (`recompile` | `remove`) only shapes the stdlib refusal message.
-spec protocol_edit_target(binary(), binary(), binary()) ->
    {ok, string(), string()} | {error, term()}.
protocol_edit_target(ProtocolBin, SelectorBin, Verb) ->
    Path =
        case beamtalk_repl_loader_changelog_entries:class_source_file(ProtocolBin) of
            nil -> "";
            FileBin -> binary_to_list(FileBin)
        end,
    case beamtalk_workspace_meta:get_protocol_source(ProtocolBin) of
        undefined ->
            case ?ENTRIES:no_source_reason(ProtocolBin) of
                <<"stdlib">> ->
                    {error, stdlib_protocol_patch_read_only_error(ProtocolBin, SelectorBin, Verb)};
                _ ->
                    {error,
                        {compile_error,
                            <<"Protocol source not available for ", ProtocolBin/binary,
                                " (it must be loaded from a file to be patched)">>}}
            end;
        Source ->
            case beamtalk_repl_loader_support:is_stdlib_path(Path) of
                true ->
                    {error, stdlib_protocol_patch_read_only_error(ProtocolBin, SelectorBin, Verb)};
                false ->
                    {ok, Path, Source}
            end
    end.

%% Splice `MethodSource` into the protocol's `Source` (as text): replace the
%% same-selector provision in place, or append after a blank line — the same
%% convention `Workspace flush` uses for a brand-new method. The result is
%% only ever a candidate: `apply_protocol_edit/5` compiles it before anything
%% is installed, and the selector is re-resolved on it here so a body declaring
%% a different selector than asked for is rejected loudly.
-spec patched_protocol_source(string(), binary(), binary(), binary()) ->
    {ok, string()} | {error, term()}.
patched_protocol_source(Source, ProtocolBin, SelectorBin, MethodSource) ->
    SourceBin = unicode:characters_to_binary(Source),
    {Span, Indent, PrevSource} =
        case beamtalk_compiler:resolve_method_span(SourceBin, ProtocolBin, SelectorBin, instance) of
            {ok, S, Prev} -> {S, beamtalk_workspace_reshape:leading_ws(Prev), Prev};
            {error, _, _} -> {undefined, ?ENTRIES:sibling_method_indent(SourceBin), undefined}
        end,
    case beamtalk_compiler:reindent_method_source(MethodSource, Indent) of
        {ok, Reindented} ->
            NewBin =
                case Span of
                    undefined ->
                        Trimmed = beamtalk_workspace_reshape:strip_trailing_newlines(SourceBin),
                        Added = beamtalk_workspace_reshape:ensure_trailing_newline(Reindented),
                        <<Trimmed/binary, "\n\n", Added/binary>>;
                    _ ->
                        beamtalk_workspace_span:splice(
                            SourceBin, Span, ?ENTRIES:match_trailing_newline(Reindented, PrevSource)
                        )
                end,
            case
                beamtalk_compiler:resolve_method_span(NewBin, ProtocolBin, SelectorBin, instance)
            of
                {ok, _, _} ->
                    {ok, unicode:characters_to_list(NewBin)};
                {error, _, _} ->
                    {error,
                        {compile_error,
                            <<"Method selector mismatch: asked to patch '", SelectorBin/binary,
                                "' but the source defines a different selector">>}}
            end;
        {error, _Reason, Msg} ->
            {error, {compile_error, Msg}}
    end.

%% Compile the edited protocol source and run it through the atomic fan-out
%% (`reload_protocol_fanout/3`: compile protocol + every source-backed user, and
%% install only if all compiled; rollback on a partial install failure).
%% `Captures` are ADR 0105 signature-generation captures taken BEFORE the
%% install for every user (see `protocol_user_captures/2`): on success each
%% user's known dependents are re-checked exactly as for a class method patch —
%% `activate_module/4`'s own shape re-check only covers field-shape changes, so
%% this is what makes a changed/removed provision's signature re-check the
%% senders of that selector on every user; on failure each capture is undone.
-spec apply_protocol_edit(
    binary(),
    string(),
    string(),
    [{binary(), beamtalk_repl_loader_recheck:capture_outcome()}],
    binary()
) -> ok | {error, term()}.
apply_protocol_edit(ProtocolBin, Path, NewSource, Captures, SelectorBin) ->
    PrebuiltIndexes = beamtalk_repl_loader_support:with_ambient_protocol_sources(
        beamtalk_repl_compiler:build_class_indexes()
    ),
    Result =
        case
            beamtalk_repl_loader_reload:compile_reload_source_by_path(
                NewSource, Path, undefined, PrebuiltIndexes
            )
        of
            {ok, protocol_definition, _Info} = ProtocolResult ->
                reload_protocol_fanout(ProtocolResult, Path, NewSource);
            {ok, _Tag, _, _, _} ->
                {error,
                    {compile_error,
                        <<"Edited source for ", ProtocolBin/binary,
                            " no longer defines a protocol">>}};
            {error, _} = Err ->
                Err
        end,
    case Result of
        {ok, _ClassNames} ->
            lists:foreach(
                fun({UserBin, Capture}) ->
                    beamtalk_repl_loader_recheck:maybe_trigger_recheck(
                        UserBin, SelectorBin, instance, Capture
                    )
                end,
                Captures
            );
        {error, Reason} ->
            lists:foreach(
                fun({UserBin, Capture}) ->
                    beamtalk_repl_loader_recheck:rollback_signature_generation(
                        UserBin, SelectorBin, instance, Capture
                    )
                end,
                Captures
            ),
            {error, Reason}
    end.

%% `{UserClassBin, Capture}` for every loaded, source-backed user of the
%% protocol — the same set `discover_fanout_targets/1` will recompile — where
%% `Capture` is `CaptureFun(UserClassBin)`.
-spec protocol_user_captures(binary(), fun(
    (binary()) -> beamtalk_repl_loader_recheck:capture_outcome()
)) ->
    [{binary(), beamtalk_repl_loader_recheck:capture_outcome()}].
protocol_user_captures(ProtocolBin, CaptureFun) ->
    case beamtalk_repl_errors:safe_to_existing_atom(ProtocolBin) of
        {ok, Protocol} ->
            {Targets, _Skipped} = discover_fanout_targets([Protocol]),
            [
                {UserBin, CaptureFun(UserBin)}
             || User <- Targets,
                UserBin <- [beamtalk_repl_loader_support:normalize_class_source_key(User)]
            ];
        {error, _} ->
            []
    end.

-spec protocol_class_side_provision_error(binary(), binary()) -> #beamtalk_error{}.
protocol_class_side_provision_error(ProtocolBin, SelectorBin) ->
    Err0 = beamtalk_error:new(runtime_error, 'Protocol'),
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([
            <<"Cannot patch class-side '">>,
            SelectorBin,
            <<"' on protocol '">>,
            ProtocolBin,
            <<"': protocols provide instance-side methods only">>
        ])
    ),
    beamtalk_error:with_hint(
        Err1, <<"Class-side provisions are not supported yet (ADR 0127 section 13).">>
    ).

%% Structured refusal for a live patch/removal against a stdlib protocol —
%% the message ADR 0127 §11 approved, mirroring
%% `beamtalk_repl_eval:stdlib_method_read_only_error/2`'s class-level one.
-spec stdlib_protocol_patch_read_only_error(binary(), binary(), binary()) -> #beamtalk_error{}.
stdlib_protocol_patch_read_only_error(ProtocolBin, SelectorBin, Verb) ->
    Err0 = beamtalk_error:new(runtime_error, 'Protocol'),
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([
            <<"Cannot ">>,
            Verb,
            <<" '">>,
            SelectorBin,
            <<"' on stdlib protocol '">>,
            ProtocolBin,
            <<"': built-in protocols are read-only in the workspace">>
        ])
    ),
    beamtalk_error:with_hint(
        Err1,
        <<"Built-in (stdlib) protocols ship with the standard library; edit them in the Beamtalk source tree and rebuild, not from the workspace.">>
    ).
