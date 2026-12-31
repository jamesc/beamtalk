%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_support).

%%% **DDD Context:** Workspace Context

-moduledoc """
Shared leaf helpers for the flush modules: conflict-map and error builders,
staging-file I/O (`stage/4`, `cleanup_tmps/1`) and the `#prepared{}`
accessor (`seq/1`). Moved verbatim out of
`beamtalk_workspace_flush` so `..._flush_sites` and `..._flush_rename` can use
them without calling back up into the orchestrator.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_workspace_flush.hrl").

-export([
    cleanup_tmps/1,
    compiler_error/3,
    conflict_map/4,
    prev_source_error/2,
    seq/1,
    source_body_error/2,
    stage/4,
    stage_text/2,
    wrap_io_error/2
]).

%%% ----------------------------------------------------------------------------
%%% Helpers
%%% ----------------------------------------------------------------------------

-doc """
Phase A staging write: put `New`, the text `File` is to have, into a temp file.
`Old` is the text it replaces, or `none` for a new file.

This is the one place a flush writes Beamtalk source, so it is also where a flush
makes sure that it does not break a file: when `New` has syntax errors and `Old`
had none, nothing is written and the answer is a `result_does_not_parse` conflict
(BT-6940). A file that was already broken is the user's to repair; an edit that
fits it is still written.

The temp name is unique per call (`beamtalk_workspace_file:write_temp/2`), not a
fixed `<file>.tmp`: with a shared name, what a flush that was killed left behind, or what
another workspace of the project stages, could be renamed into place half-written.
""".
-spec stage(binary(), binary() | none, binary(), [term()]) ->
    {ok, string()} | {conflict, map()} | {error, #beamtalk_error{}}.
stage(File, Old, New, Entries) ->
    case new_syntax_errors(Old, New) of
        {ok, []} ->
            stage_text(File, New);
        {ok, [First | _]} ->
            {conflict,
                conflict_map(File, <<"result_does_not_parse">>, Entries, <<
                    "The file would no longer compile with these edits, so it was left as "
                    "it is (",
                    First/binary,
                    "). Edit the file by hand, or undo the edits"
                >>)};
        {error, Reason, Message} ->
            {error, compiler_error(File, Reason, Message)}
    end.

-doc "`stage/4` for a text that isn't Beamtalk source.".
-spec stage_text(binary(), binary()) -> {ok, string()} | {error, #beamtalk_error{}}.
stage_text(File, New) ->
    AbsPath = beamtalk_native_text:to_native(File),
    _ = filelib:ensure_dir(AbsPath),
    %% BT-5409: tracked, so a workspace stopped before the commit deletes it.
    case beamtalk_workspace_staging:stage(AbsPath, New) of
        {ok, Tmp} -> {ok, Tmp};
        {error, _} = Err -> wrap_io_error(Err, File)
    end.

%% The syntax errors of `New`, or none if `Old` had some already.
-spec new_syntax_errors(binary() | none, binary()) ->
    {ok, [binary()]} | {error, atom(), binary()}.
new_syntax_errors(Old, New) ->
    case beamtalk_compiler:parse_errors(New) of
        {ok, [_ | _] = Errors} when is_binary(Old) ->
            case beamtalk_compiler:parse_errors(Old) of
                {ok, []} -> {ok, Errors};
                {ok, _} -> {ok, []};
                {error, _, _} = Err -> Err
            end;
        Result ->
            Result
    end.

-doc "The compiler could not be asked about the text of `File`, so nothing is written.".
-spec compiler_error(binary() | undefined, atom(), binary()) -> #beamtalk_error{}.
compiler_error(File, Reason, Message) ->
    Err0 = beamtalk_error:new(flush_io_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'flush'),
    Err2 = beamtalk_error:with_message(
        Err1,
        iolist_to_binary([
            <<"Could not check the new text of ">>,
            file_label(File),
            <<": ">>,
            Message,
            <<". Nothing was written; the edits are still pending">>
        ])
    ),
    beamtalk_error:with_details(Err2, #{reason => Reason}).

%% Undo Phase A staging for every not-yet-committed `Prepared` record, so an
%% aborted flush (Phase A conflict on another file, or a Phase B failure
%% partway through) leaves no stale staging artefact behind. Dispatches by
%% `op` (ADR 0113) since `write` and `delete` staged different things:
-spec cleanup_tmps([#prepared{}]) -> ok.
cleanup_tmps(Prepared) ->
    lists:foreach(fun cleanup_one/1, Prepared),
    ok.

%% `write` (patch / new-class / remove-method): delete the freshly-written
%% `<file>.tmp` — the original `file` was never touched, so there is nothing
%% else to undo.
cleanup_one(#prepared{op = write, tmp = Tmp}) ->
    beamtalk_workspace_staging:discard(Tmp);
%% `delete` (class removal) whose stage-rename happened *in this flush
%% attempt* (`pre_existing = true`, per `prepare_remove_class/3`): rename the
%% staged file back to its original location, undoing our own Phase A step —
%% Phase A promises "no rename happened" on a whole-flush abort.
cleanup_one(#prepared{op = delete, tmp = Tmp, file = File, pre_existing = true}) ->
    _ = file:rename(Tmp, beamtalk_native_text:to_native(File)),
    ok;
%% `delete` whose stage-rename was already sitting on disk *before* this
%% flush attempt began (`pre_existing = false` — a resumed mid-delete-crash
%% recovery, ADR 0113): this attempt did not perform that rename, so aborting
%% must leave it exactly as found for a future flush to resume, not un-stage
%% work a different (earlier) attempt already committed to.
cleanup_one(#prepared{op = delete, pre_existing = false}) ->
    ok;
%% `noop` (already-gone soft success): no I/O happened, nothing to undo.
cleanup_one(#prepared{op = noop}) ->
    ok;
%% `move` (class rename, ADR 0114): delete the freshly-written
%% `<new_path>.tmp` — Phase A never touches `old_path` for a move (only
%% reads it), so, exactly like `write`, there is nothing else to undo.
cleanup_one(#prepared{op = move, tmp = Tmp}) ->
    beamtalk_workspace_staging:discard(Tmp);
%% `move_noop` (the move already completed in an earlier attempt): no I/O
%% happened this round, nothing to undo.
cleanup_one(#prepared{op = move_noop}) ->
    ok.

-spec seq(term()) -> non_neg_integer().
seq(E) ->
    beamtalk_workspace_changelog:entry_seq(E).

-spec conflict_map(binary(), binary(), [term()], binary()) -> map().
conflict_map(File, Reason, Entries, Detail) ->
    #{
        file => File,
        reason => Reason,
        seqs => [seq(E) || E <- Entries],
        detail => Detail
    }.

-spec source_body_error(binary() | undefined, term()) -> #beamtalk_error{}.
source_body_error(File, Reason) ->
    Err0 = beamtalk_error:new(source_body_unreadable, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'flush'),
    Err2 = beamtalk_error:with_message(
        Err1,
        iolist_to_binary([
            <<"Could not read recorded patch body from ChangeLog sources/ for ">>,
            file_label(File)
        ])
    ),
    beamtalk_error:with_details(Err2, #{reason => Reason}).

-spec prev_source_error(binary() | undefined, term()) -> #beamtalk_error{}.
prev_source_error(File, Reason) ->
    Err0 = beamtalk_error:new(prev_source_unreadable, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'flush'),
    Err2 = beamtalk_error:with_message(
        Err1,
        iolist_to_binary([
            <<"Could not read recorded prior body from ChangeLog sources/ for ">>,
            file_label(File)
        ])
    ),
    beamtalk_error:with_details(Err2, #{reason => Reason}).

-spec wrap_io_error({error, term()}, binary()) -> {error, #beamtalk_error{}}.
wrap_io_error({error, Reason}, File) ->
    Err0 = beamtalk_error:new(flush_io_error, 'Workspace'),
    Err1 = beamtalk_error:with_selector(Err0, 'flush'),
    Err2 = beamtalk_error:with_message(
        Err1,
        iolist_to_binary([<<"I/O error writing staging file for ">>, file_label(File)])
    ),
    {error, beamtalk_error:with_details(Err2, #{reason => Reason})}.

-spec file_label(binary() | undefined) -> binary().
file_label(undefined) -> <<"<unknown>">>;
file_label(File) when is_binary(File) -> File.
