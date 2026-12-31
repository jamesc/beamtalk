%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_changelog).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
Append-only ChangeLog for live in-memory method mutations (ADR 0082 Phase 1).

The ChangeLog is the workspace-local record of every in-memory class/method
mutation made via the live-edit path (`Counter >> sel`, `compile:source:`,
`tryCompile:source:`, `Workspace newClass:at:`). It is both the *dirty-state*
tracker — "what has the running workspace changed relative to disk?" — and the
*undo* store. It lives in the **Workspace context** (not the REPL) because it is
consumed cross-surface by REPL, MCP, LSP, and the browser IDE.

This module owns the gen_server that serialises log appends (and, in a later
phase, flush-start reads). Live state is held in an ETS table for fast,
concurrent reads; durable state is a two-part on-disk layout per the ADR:

```
<workspace>/changes/
  changes.jsonl              % one compact JSON object per ChangeEntry
  sources/
    000142-source.bt        % the patched method body (source_ref)
    000142-prev.bt          % the prior on-disk body (prev_source_ref), if any
  archive/
    changes-<ts>.jsonl.gz    % rotated metadata segment
    sources-<ts>.tar.gz      % rotated source bodies
```

The metadata line stays small (well under ~300 chars) regardless of method
size because the bodies live in `sources/` as plain `.bt` files — `cat`, `less`,
`bt fmt`, `diff`, and syntax highlighting all work on them without escaping.

### ChangeEntry schema

Each `changes.jsonl` line is a JSON object with these fields (ADR 0082,
*ChangeLog format*):

| Field                  | Type                                                      | Notes |
|------------------------|-------------------------------------------------------------|-------|
| `ts`                   | integer (ms since epoch)                                     | append time |
| `seq`                  | integer                                                      | monotonic per workspace |
| `epoch`                | integer                                                      | bumped each workspace start |
| `class`                | string                                                       | e.g. `"Counter"` |
| `selector`             | string \| null                                              | null for `new-class` |
| `kind`                 | `"instance"`\|`"class"`\|`"new-class"`\|`"remove-method"`\|`"remove-class"`\|`"rename-class"`\|`"rename-method"` | open enum |
| `side`                 | `"instance"`\|`"class"`\|null                               | ADR 0112: explicit only for `"remove-method"`/`"rename-method"` (ADR 0114); legacy `"instance"`/`"class"`-kind entries derive it from `kind` (`entry_side/1`); always null for `"remove-class"`/`"rename-class"` (no method-level target) |
| `source_ref`           | string \| null                                              | null for `"remove-method"`/`"remove-class"`/`"rename-class"`/`"rename-method"` (nothing replaces the deleted text; a multi-site entry's per-site bodies live under `sites` instead) |
| `prev_source_ref`      | string \| null                                              | null for `new-class`; the removed class's full prior source for `"remove-class"`; null for `"rename-class"`/`"rename-method"` (superseded by `sites`) |
| `undo_source_ref`      | string, or absent                                           | `"class-def"`-only: the class's whole live source before it was redefined, for `revert:` |
| `undo_source_file`     | string, or absent                                           | `"class-def"`-only: the class's file before it was redefined, for `revert:` |
| `undo_module`          | string, or absent                                           | `"class-def"`-only: the class's module before it was redefined, for `revert:` |
| `without_save`         | `true`, or absent                                           | ADR 0169: the edit was made on a connection without `save` access; autoflush waits while it is pending |
| `turn`                 | string, or absent                                           | ADR 0169: the question of the IDE's agent that the edit was made for, as `beamtalk_workspace_turns` knew it |
| `cancelled_at`         | integer, or absent                                          | the `seq` the next entry was to get when this one was undone or dropped (`cancelled`) |
| `sourceFile`           | string \| null                                              | null for stdlib/dynamic; also null for `"rename-class"`/`"rename-method"` (ambiguous for a multi-file entry — see `sites`) |
| `span`                 | `{start,end}` \| null                                       | null for `new-class` and `"remove-class"` (no byte range within a whole-file removal); the excised span for `"remove-method"` (a future flush-excise step); null for `"rename-class"`/`"rename-method"` (see `sites`) |
| `old_class`            | string \| null                                              | ADR 0114: `"rename-class"`-only — the pre-rename class name |
| `old_selector`         | string \| null                                              | ADR 0114: `"rename-method"`-only — the pre-rename selector (`selector` holds the new one) |
| `old_path`/`new_path`  | string \| null                                              | ADR 0114: `"rename-class"`-only — the file path before/after a rename that also moves the backing file; null for a dynamic class |
| `sites`                | `[{class,sourceFile,span,source_ref,prev_source_ref}\|null,...] \| null` | ADR 0114: `"rename-class"`/`"rename-method"`-only — `sites[0]` is the definition/declaration site (`null` only for a dynamic class with no backing file), `sites[1..]` are every other rewritten reference. A `"rename-method"` site also has `method` (`{class,selector,side,start,indent}`): the method that holds it, where that method started and the indentation it started with (`indent` is left out for a class header, and in entries from before BT-7154); `written` is true once a flush that then failed on another file wrote it (BT-6910) |
| `candidate_sites`      | `[{sourceFile,span},...] \| null`                           | ADR 0114: `"rename-method"`-only — reported, never auto-rewritten senders; no `source_ref`/`prev_source_ref` since nothing here is ever spliced |
| `after_rename`         | integer \| null                                             | BT-6910: the `seq` of the `"rename-method"` entry this method edit was made after, when that rename was pending and had changed the method; `span`/`prev_source_ref` then refer to the renamed file |
| `intent`               | `"durable"`\|`"ephemeral"`                                  | |
| `flushable`            | boolean                                                      | true iff in-project source; for `"rename-class"`/`"rename-method"`, true iff every entry in `sites` (never `candidate_sites`) resolves to a flushable file |
| `not_flushable_reason` | string \| null                                              | `"stdlib"`/`"dynamic"`/`"no-source-file"`/`"dependency:<path>"`; `"rename-class"` is `"dynamic"`\|null only (ADR 0114 refuses stdlib/dependency before any entry exists); `"rename-method"` is `"stdlib"`\|`"dynamic"`\|`"dependency:<path>"`\|null (ADR 0114 § ChangeLog schema) |
| `author`               | string                                                       | session/tool id |
| `author_kind`          | `"human"`\|`"agent"`                                        | audit metadata |

### Restart semantics

The on-disk log survives workspace restart; the in-memory BEAM module state does
not. On startup the gen_server reads `changes.jsonl`, assigns a **fresh epoch**
(prior `max(epoch)` + 1), and tags every pre-existing entry as belonging to a
prior epoch. An entry is additionally tagged `orphan` when its recorded
`prev_source` no longer matches the current on-disk content of `sourceFile` (the
disk advanced — via VSCode/git/another flush — while the workspace was down).
Prior-epoch and orphan entries are excluded from the active dirty view; they
remain in the log for audit.

### Scope (Phase 1)

This module implements the gen_server, the append API, the two-part persistence,
restart epoch/orphan tagging, and the bounded ring with archive rotation. The
install hook that *emits* entries, `Workspace flush`, and the `change_log.bt`
stdlib facade are later phases. In run mode (no workspace, no
`workspace_id`) the gen_server keeps state in ETS only and never touches disk —
release nodes do not start a workspace, so this code is a no-op there.
""".

-include_lib("kernel/include/logger.hrl").

%% Upper bound on one `append/1` call (BT-5084); see the comment there.
%% `changelog_append_timeout_ms` (application env) overrides it; tests lower it.
-define(DEFAULT_APPEND_TIMEOUT_MS, 60000).
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_workspace_changelog.hrl").
-include("beamtalk_workspace_changelog_state.hrl").

%% Public API
-export([
    start_link/1,
    append/1,
    entries/0,
    active_entries/0,
    durable_pending/0,
    is_durable_pending/1,
    flushable_pending/0,
    waiting_for_save/0,
    written_by_a_flush/0,
    hidden_by_tries/0,
    unflushable_pending/0,
    current_source/1,
    pending_new_class_source/1,
    mark_flushed/1,
    mark_flushed/2,
    mark_flushed/3,
    entry_open_sites/1,
    retire_entries/1,
    retire_new_class_or_append/2,
    retire_added_method_or_append/1,
    pending_target_seqs/1,
    pending_seqs_since_defined/1,
    edit_bodies/1,
    is_in_file/1,
    without_undone/1,
    is_of_class/2,
    current_class/1,
    renamed_classes/0,
    clear/0,
    find_revert_target/2,
    find_revert_target/3,
    method_before/1,
    recorded_text_before/3,
    edits_since_defined/3,
    since_loaded/2,
    had_file/1,
    rewrote/3,
    %% ADR 0114: per-site body persistence for the shared
    %% multi-site rewrite mechanism — see this function's doc.
    store_site_body/1
]).

%% The `Workspace changeLog` / `dirtyMethods` views live in
%% `beamtalk_workspace_changelog_views` (the Beamtalk FFI surface, ADR 0082
%% Phase 1); these two helpers are exported for that module.
-export([
    is_active/1,
    survivor_seqs/1
]).

%% Accessors on the opaque entry type (used by callers and tests).
-export([
    entry_seq/1,
    entry_epoch/1,
    entry_class/1,
    entry_selector/1,
    entry_kind/1,
    entry_intent/1,
    known_entry_kinds/0,
    entry_side/1,
    entry_author/1,
    entry_author_kind/1,
    entry_source_file/1,
    entry_undo_source_file/1,
    entry_span/1,
    %% The `remove-class` op reports whether its entry can be flushed (BT-5728).
    entry_flushable/1,
    entry_name/1,
    entry_flushed/1,
    entry_cancelled/1,
    entry_cancelled_at/1,
    entry_save_mark/1,
    entry_is_prior_epoch/1,
    changed_code_since/2,
    entry_not_flushable_reason/1,
    read_source_body/1,
    source_body_path/1,
    read_prev_source_body/1,
    read_undo_source/1,
    %% ADR 0114: reads a `site()`'s own ref directly, for
    %% `beamtalk_workspace_flush`'s multi-site rename-class splice — see this
    %% function's own doc for why it cannot reuse `read_source_body/1`/
    %% `read_prev_source_body/1` verbatim.
    read_site_body/1,
    %% ADR 0114.
    entry_old_class/1,
    entry_old_selector/1,
    entry_old_path/1,
    entry_new_path/1,
    entry_sites/1,
    entry_after_rename/1
]).

%% ADR 0114: shadow-detection and flushability helpers for the
%% multi-site `'rename-class'`/`'rename-method'` kinds.
-export([
    shadow_key/1,
    with_shadow_keys/1,
    sites_flushable/1
]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

%% Exported for tests only (BT-4903): no production caller.
-ifdef(TEST).
-export([
    rotation_stuck/0,
    size/0,
    epoch/0,
    entry_is_orphan/1,
    entry_source_ref/1,
    entry_prev_source_ref/1,
    entry_candidate_sites/1,
    target_key/1,
    read_source_file/1
]).
-endif.

-opaque entry() :: #entry{}.

%% Input map accepted by append/1. Bodies (`source`, `prev_source`) are passed
%% in full; the gen_server writes them to sources/ and stores only the refs.
%% `source` is optional (ADR 0112): a `'remove-method'` entry has no new body
%% to store — omitting it leaves `source_ref` (and therefore the on-disk
%% `sources/<seq>-source.bt` file) absent, matching the ADR's `source_ref:
%% null` schema bullet.
-type moved_files() :: #{non_neg_integer() => {Old :: binary(), New :: binary()}}.

-type append_input() :: #{
    class := binary(),
    kind := kind(),
    intent := intent(),
    flushable := boolean(),
    author := binary(),
    author_kind := author_kind(),
    selector => binary() | undefined,
    side => side(),
    source => binary() | undefined,
    prev_source => binary() | undefined,
    prev_absent => true | undefined,
    without_save => true,
    turn => binary(),
    %% A ref from `store_site_body/1`, not a body.
    undo_source_ref => binary() | undefined,
    undo_source_file => binary() | undefined,
    undo_module => binary() | undefined,
    source_file => binary() | undefined,
    span => span() | undefined,
    not_flushable_reason => binary() | undefined,
    %% ADR 0114: see the matching `#entry{}` fields' docs above.
    old_class => binary() | undefined,
    old_selector => binary() | undefined,
    old_path => binary() | undefined,
    new_path => binary() | undefined,
    sites => [site() | undefined] | undefined,
    candidate_sites => [candidate_site()] | undefined,
    after_rename => non_neg_integer() | undefined
}.

-export_type([
    entry/0,
    append_input/0,
    kind/0,
    side/0,
    intent/0,
    author_kind/0,
    span/0,
    site/0,
    site_method/0,
    candidate_site/0
]).

%%% ----------------------------------------------------------------------------
%%% Public API
%%% ----------------------------------------------------------------------------

-doc """
Start the ChangeLog gen_server, registered locally under the module name.

`Config` is a map; the only field consulted in Phase 1 is `workspace_id`
(binary). When absent or `undefined` the server runs in *memory-only* mode
(run mode / tests with no workspace): ETS holds the live entries and nothing is
written to disk. When present, durable state lives under
`<home>/.beamtalk/workspaces/<workspace_id>/changes/`.
""".
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, Config, []).

-doc """
Append a ChangeEntry to the log.

Writes the source bodies to `sources/` and the metadata line to `changes.jsonl`
crash-safely (bodies first, then the metadata line that references them, so a
crash never leaves a metadata line pointing at a missing body), assigns the next
sequence number, and inserts the entry into ETS. Returns the assigned `seq`.

The append is serialised by the gen_server, so concurrent callers cannot
interleave sequence numbers or partial writes.
""".
-spec append(append_input()) -> {ok, non_neg_integer()} | {error, #beamtalk_error{}}.
append(Input) when is_map(Input) ->
    record({append, with_save_mark(Input)}).

%% Whether the edit was made without `save` access, and for which question of a hosted agent
%% (ADR 0169 Decision 4): read here, in the process that makes the edit, not in the server.
-spec with_save_mark(append_input()) -> append_input().
with_save_mark(Input) ->
    case beamtalk_refactor_support:save_mark() of
        may_save -> Input;
        {no_save, undefined} -> Input#{without_save => true};
        {no_save, Turn} -> Input#{without_save => true, turn => Turn}
    end.

-doc """
Return all entries (including prior-epoch and orphan), oldest first.

Returns `[]` when the ChangeLog server has not been started (the ETS table is
absent), so callers on a node without a workspace do not crash.

`?ETS_TABLE` is an `ordered_set` keyed by the monotonic `seq`, so table
traversal already yields ascending key order — no per-call sort needed.
""".
-spec entries() -> [entry()].
entries() ->
    case ets:info(?ETS_TABLE, id) of
        undefined ->
            [];
        _ ->
            [E || {_Seq, E} <- ets:tab2list(?ETS_TABLE)]
    end.

-doc """
Return only *active* entries — those from the current epoch that are not
orphaned and have not been flushed to disk. This is the dirty-state view that
`Workspace changes` is backed by; entries already written to disk by
`Workspace flush` (ADR 0082 Phase 2) drop out of this view but stay in the log
for audit.
""".
-spec active_entries() -> [entry()].
active_entries() ->
    [E || E <- entries(), is_active(E)].

%% Whether an entry is part of the active dirty view: current epoch, not
%% orphaned, and not yet flushed to disk. Shared by `active_entries/0` and the
%% shadow computation (`survivor_seqs/1`) so both agree on what "active" means.
-spec is_active(#entry{}) -> boolean().
is_active(#entry{prior_epoch = Prior, orphan = Orphan, flushed = Flushed}) ->
    (not Prior) andalso (not Orphan) andalso (not Flushed).

-doc "The active entries that belong in a file, whether or not a flush can write them.".
-spec durable_pending() -> [entry()].
durable_pending() ->
    [E || E <- entries(), is_durable_pending(E)].

-doc """
Whether an entry is an active one that belongs in a file. The command line reads
the same from a log on disk (`unsaved_edits.rs`), for a node that it cannot ask;
`tests/conformance/unsaved_edits_conformance.json` holds both to one rule.
""".
-spec is_durable_pending(entry()) -> boolean().
is_durable_pending(#entry{intent = Intent} = E) ->
    is_active(E) andalso Intent =:= durable.

-doc """
Return the entries that are candidates for `Workspace flush` (ADR 0082 Phase 2):
durable intent, flushable, not yet flushed, and active (current epoch, not
orphaned). Ordered by sequence number ascending so the caller can apply them
in append order.
""".
-spec flushable_pending() -> [entry()].
flushable_pending() ->
    %% BT-6910: an older edit whose newer version cannot be written stays pending
    %% behind it (`unflushable_pending/0` reports that one). Writing the older one
    %% would put a version in the file that is not the live one.
    Superseded = maps:from_list([
        {Key, E#entry.seq}
     || {Key, E} <- with_shadow_keys(unflushable_pending())
    ]),
    [
        E
     || {Key, E} <- with_shadow_keys(durable_pending()),
        E#entry.flushable,
        E#entry.seq > maps:get(Key, Superseded, -1)
    ].

-doc """
The edits that autoflush waits for (ADR 0169 Decision 4): made on a connection without `save`
access, and what a flush would write now. An edit that a newer one of the same target replaced
is not among them, since a flush writes the newer one; nor is one that says what the file says.

An edit of a whole text stands for the older ones too: whoever changed a file, or the head of a
class, after such a connection did has that one's part in it.
""".
-spec waiting_for_save() -> [entry()].
waiting_for_save() ->
    Pending = with_shadow_keys(flushable_pending()),
    [
        E
     || {Key, E} <- with_shadow_keys(written_by_a_flush()),
        E#entry.without_save =:= true orelse
            (is_whole_text(E) andalso
                lists:any(
                    fun({K, #entry{without_save = Without}}) ->
                        K =:= Key andalso Without =:= true
                    end,
                    Pending
                )),
        not beamtalk_workspace_changelog_views:is_clean(E)
    ].

%% Whether an edit was made from all of the text that was there, and keeps what it didn't change.
-spec is_whole_text(entry()) -> boolean().
is_whole_text(#entry{kind = Kind}) ->
    lists:member(Kind, [file, 'class-def', 'new-class']).

-doc """
The edits that a flush would write although something else runs: a later try of the same method,
which no flush writes. The view of the active entries leaves them out as shadowed, so without
this nobody sees that they are not saved. An edit that says what the file says is not among them.

Each comes with the sequence numbers of the tries that hide it, oldest first.
""".
-spec hidden_by_tries() -> [{entry(), [non_neg_integer()]}].
hidden_by_tries() ->
    Active = with_shadow_keys(active_entries()),
    [
        {E, Tries}
     || {Key, E} <- with_shadow_keys(written_by_a_flush()),
        [_ | _] = Tries <- [[S || {K, #entry{seq = S}} <- Active, K =:= Key, S > E#entry.seq]],
        not beamtalk_workspace_changelog_views:is_clean(E)
    ].

-doc "The newest edit of each target that a flush can write, oldest first.".
-spec written_by_a_flush() -> [entry()].
written_by_a_flush() ->
    Newest = maps:from_list(with_shadow_keys(flushable_pending())),
    lists:keysort(#entry.seq, maps:values(Newest)).

-doc """
The durable entries that no flush can write: live edits of a class without a
file of its own in this project, or edits whose place in the file could not be
found. Active entries only, and only the newest one per target. `Workspace
flush` reports them as skipped, so work that stays in memory is never silent.
""".
-spec unflushable_pending() -> [entry()].
unflushable_pending() ->
    %% A trial edit made since does not stand in for the durable one before it.
    Durable = durable_pending(),
    Survivors = survivor_seqs(Durable),
    [
        E
     || {Key, E} <- with_shadow_keys(Durable),
        not E#entry.flushable,
        maps:get(Key, Survivors) =:= E#entry.seq
    ].

-doc """
The text that a pending edit of `File` applies to: the file, or, while the
class it will hold is new and not flushed yet, the source of that class.

A flush writes a new class's source first and splices the later edits into it,
so byte spans taken from this text hold in both cases, also when the class is
flushed before the edits are.
""".
-spec current_source(binary()) -> {ok, binary()} | {error, term()}.
current_source(File) ->
    Path = beamtalk_native_text:to_native(File),
    case file:read_file(Path) of
        {error, enoent} ->
            case pending_new_class_source(File) of
                {ok, _} = Ok -> Ok;
                %% A flush may have written the class between the two reads.
                error -> file:read_file(Path)
            end;
        Result ->
            Result
    end.

-doc """
The source of the new class that is waiting to be written to `File`, or `error`
if there is none.
""".
-spec pending_new_class_source(binary()) -> {ok, binary()} | error.
pending_new_class_source(File) ->
    New = [
        E
     || E <- flushable_pending(),
        E#entry.kind =:= 'new-class',
        E#entry.source_file =:= File
    ],
    case New of
        [E] ->
            case read_source_body(E) of
                {ok, Body} -> {ok, Body};
                {error, _} -> error
            end;
        _ ->
            error
    end.

-doc """
Mark the entries with the given sequence numbers as flushed.

Called by `Workspace flush` after successfully writing their patches to disk.
The entries stay in the on-disk log (audit history is preserved) but drop out
of the active view. The on-disk metadata segment is rewritten so the flushed
flag survives workspace restart.

Returns `ok` on success and `{error, Reason}` if rewriting the on-disk log
segment fails (disk full, permissions, etc.); callers should log and continue
rather than retry, since the in-memory entries' flushed flag is only flipped
after a successful rewrite. Idempotent: passing the empty list or seqs not in
the log is a successful no-op (defensive callers can pass the full pending set
without checking emptiness first).
""".
-spec mark_flushed([non_neg_integer()]) -> ok | {error, term()}.
mark_flushed(Seqs) ->
    mark_flushed(Seqs, #{}).

-doc """
`mark_flushed/1`, and record for each `'rename-method'` entry in `Written` the files
that already hold the rename although writing another of its files failed
(BT-6910). That entry stays pending, and `entry_open_sites/1` no longer has the
sites in those files. Whether a file is done cannot be told from its text: a new
method may have the old selector again.

Once the removal of a class is written, the class's older unsaved edits have nothing to
be written to or undone in, so they are retired with it (BT-7087).
""".
-spec mark_flushed([non_neg_integer()], #{non_neg_integer() => [binary()]}) ->
    ok | {error, term()}.
mark_flushed(Seqs, Written) ->
    mark_flushed(Seqs, Written, #{}).

-doc """
`mark_flushed/2`, after the class renames in `Moved` (by seq) have moved a file from the first
path to the second. What was made later and is still pending has the first one for its places in
that file, so it gets the second.
""".
-spec mark_flushed([non_neg_integer()], #{non_neg_integer() => [binary()]}, moved_files()) ->
    ok | {error, term()}.
mark_flushed([], Written, _Moved) when map_size(Written) =:= 0 ->
    ok;
mark_flushed(Seqs, Written, Moved) when is_list(Seqs), is_map(Written), is_map(Moved) ->
    gen_server:call(?MODULE, {mark_flushed, Seqs, Written, Moved}).

-doc """
Retire the entries with the given sequence numbers without writing anything to
disk (BT-5084): like `mark_flushed/1` they drop out of the active view, but they
are marked `cancelled`, so history does not report them as flushed. Used when a
class that was created in this session and never flushed is removed, and when an
undo leaves nothing to write.
""".
-spec retire_entries([non_neg_integer()]) -> ok | {error, term()}.
retire_entries([]) ->
    ok;
retire_entries(Seqs) when is_list(Seqs) ->
    %% BT-5110: the same bound as `append/1`; the server can be busy rotating.
    try
        gen_server:call(?MODULE, {retire_entries, Seqs}, call_timeout())
    catch
        exit:Reason -> {error, {changelog_unreachable, Reason}}
    end.

-doc """
Record the removal of the class `ClassNameBin` in one server call (BT-5190):
when the class has a pending `'new-class'` entry (created this session, never
flushed) the class's pending entries are retired, since there is no file to
remove, and `{ok, cancelled}` is answered; otherwise `Input` (the
`'remove-class'` entry) is appended and `{ok, {appended, Seq}}` answered. A
failed retire falls back to the append, in the same call.

Deciding and acting in the server closes two windows a caller-side check left
open. A `'new-class'` append whose caller timed out is still queued, not yet in
ETS, when the class is removed: the gen_server handles calls in order, so that
append lands first and this call sees it, instead of appending a
`'remove-class'` behind it. And a caller whose own call times out leaves the
decision to the server, which completes it either way, so a later failure of the
retire cannot leave a `'new-class'` pending without a `'remove-class'`.
""".
-spec retire_new_class_or_append(binary(), append_input()) ->
    {ok, cancelled | {appended, non_neg_integer()}} | {error, #beamtalk_error{}}.
retire_new_class_or_append(ClassNameBin, Input) when is_binary(ClassNameBin), is_map(Input) ->
    gen_server:call(
        ?MODULE,
        {retire_new_class_or_append, ClassNameBin, with_save_mark(Input)},
        call_timeout()
    ).

-doc """
Record the removal of a method that is not in its file. When the method was
added live and never flushed, its pending entries are retired instead
(`{ok, cancelled}`): there is nothing to take out of the file, and left pending
they would bring the method back at the next flush. Without such entries the
removal itself is appended. One server call decides and acts, as in
`retire_new_class_or_append/2`.
""".
-spec retire_added_method_or_append(append_input()) ->
    {ok, cancelled} | {ok, {appended, non_neg_integer()}} | {error, term()}.
retire_added_method_or_append(#{class := _, selector := _, side := _} = Input) ->
    record({retire_added_method_or_append, with_save_mark(Input)}).

%% Ask the server to record one change, answering a timeout as an error.
-spec record(term()) -> term().
record(Request) ->
    %% A large finite timeout (BT-5084): the server completes every append it
    %% receives (rotation can run inside the call), so a caller timeout can report
    %% a failure for an entry that is then recorded anyway. That is accepted over
    %% hanging an eval or load forever on a stalled disk; the caller shows the
    %% "could not be recorded" warning and the cause is logged.
    Timeout = call_timeout(),
    try
        gen_server:call(?MODULE, Request, Timeout)
    catch
        exit:{timeout, _} ->
            ?LOG_ERROR(
                "ChangeLog append timed out; the entry may still be recorded",
                #{timeout_ms => Timeout, domain => [beamtalk, runtime]}
            ),
            {error, append_error(timeout)}
    end.

-doc """
The seqs of every active entry with the `shadow_key/1` `Target`, not only the
newest: a method that was added and then patched again has one entry per patch,
and none of them is on disk. Retiring only the newest would leave an older one
for the next flush to write.
""".
-spec pending_target_seqs(shadow_key()) -> [non_neg_integer()].
pending_target_seqs(Target) ->
    [
        E#entry.seq
     || {Key, E} <- with_shadow_keys(active_entries()),
        Key =:= Target
    ].

-doc """
`pending_target_seqs/1` without the edits from before the class was replaced as a whole.
Taking back an added method of a class without a file leaves those pending: they belong
to the definition that undoing the replacement brings back. Once the class was loaded
from its file again they have nothing to go back to, and a flush would write them, so all
of `pending_target_seqs/1` go then.
""".
-spec pending_seqs_since_defined(shadow_key()) -> [non_neg_integer()].
pending_seqs_since_defined(Target) ->
    {Class, Selector, Side} =
        case Target of
            {C, Sel, Sd} -> {C, Sel, Sd};
            {C, Sel, Sd, {after_rename, _}} -> {C, Sel, Sd}
        end,
    Since =
        case Class of
            %% Something took the name since: nothing is as recent as that.
            {_, {name_lost_by, _}} -> [];
            _ -> [E#entry.seq || E <- edits_since_defined(Class, Selector, Side)]
        end,
    [Seq || Seq <- pending_target_seqs(Target), lists:member(Seq, Since)].

%% The caller's wait for a ChangeLog call that can queue behind a rotation.
-spec call_timeout() -> timeout().
call_timeout() ->
    application:get_env(
        beamtalk_workspace, changelog_append_timeout_ms, ?DEFAULT_APPEND_TIMEOUT_MS
    ).

-ifdef(TEST).
-doc """
Total number of entries in the log (all epochs).

Returns `0` when the ChangeLog server has not been started (the ETS table is
absent).
""".
-spec size() -> non_neg_integer().
size() ->
    case ets:info(?ETS_TABLE, size) of
        undefined -> 0;
        N -> N
    end.
-endif.

-ifdef(TEST).
-spec rotation_stuck() -> boolean().
rotation_stuck() ->
    #state{rotation_stuck = Stuck} = sys:get_state(?MODULE),
    Stuck.

-doc "The epoch assigned to entries appended in this session.".
-spec epoch() -> non_neg_integer().
epoch() ->
    gen_server:call(?MODULE, epoch).
-endif.

-doc """
Discard all entries from the in-memory log and truncate the on-disk metadata
segment. Source bodies in `sources/` are left in place (they are cheap and a
later `revert:`/audit flow may still want them; rotation prunes them). Used by
`Workspace changes clear` (ADR 0082 Phase 4) and by tests.
""".
-spec clear() -> ok.
clear() ->
    gen_server:call(?MODULE, clear).

-doc """
Find the most recent active ChangeEntry for `(Class, Selector)` and return its
recorded prior source body (ADR 0082 Phase 4; add/new-class/class-side
extensions; `remove-class` extension ADR 0113).

Used by `Workspace changes revert: aMethod` to look up the pre-patch state that
must be restored. Returns:

  - `{ok, PrevBody, Entry}` when an active entry for the target exists *and* its
    prior body can be recovered (from a recorded `prev_source_ref`, or from the
    current on-disk body) — the typical method-*modify* revert path. The entry's
    `kind` (`instance`/`class`) tells the caller which side to re-install on. This
    is also the path a `'remove-method'` entry reaches: its `prev_source_ref` is
    the removed method's pre-removal body, so re-installing it (on the entry's
    recorded `side`) is exactly what undoes the removal (ADR 0112).
  - `{remove, Entry}` when the most recent active entry is an *addition*: a
    brand-new method whose selector did not exist before the patch (no recorded
    prior body AND the selector is absent from the on-disk source / the class has
    no on-disk source), or a `new-class` entry. The pre-patch state was "this did
    not exist", so revert is a removal rather than a body re-install.
  - `{reinstall_class, PrevBody, Entry}` when the most recent active entry is a
    `'remove-class'` (ADR 0113): the pre-removal state was "this class
    existed", recorded as the whole-file `prev_source_ref` `capture_class_removal_
    snapshot/1` captures before teardown (falling back to a direct read of the
    entry's own `sourceFile` — `recover_class_prev_from_disk/1` — when the
    recorded body itself is unreadable, e.g. pruned by ChangeLog rotation).
    Revert recompiles and reinstalls the whole class from `PrevBody`, not a
    single-method patch.
  - `{revert_trials, Trials}` when the most recent active entries, newest first, are
    trial edits (`tryCompile:source:`) over a saved change that is still pending
    (BT-6979): only the trials are to be undone.
  - `{revert_rename, Entry}` when the most recent active entry is a
    `'rename-class'`/`'rename-method'` (ADR 0114): a multi-site
    target, not a single prior body — the caller (`beamtalk_repl_loader:
    revert_rename_sites/2`) rewrites every one of `Entry`'s own `sites` back
    to its own recorded `prev_source_ref`, against that site's own recorded
    location, rather than a single `PrevBody` this function could return.
  - `{error, no_entry}` when no active entry targets `(Class, Selector)`
    (nothing to revert: either never patched, or already reverted/flushed).
  - `{error, no_prev_source}` when the most recent entry is a *modify* whose
    prior body is genuinely unrecoverable (the recorded body is missing AND the
    on-disk source exists but the span can no longer be resolved — e.g. the file
    advanced under us), or a `'remove-class'` entry whose prior body cannot be
    recovered from either the ChangeLog's recorded copy or the entry's own
    `sourceFile` (no `sourceFile` recorded at all — a dynamically-defined class
    — or the file itself can no longer be read). We must not silently delete/skip
    a method or class that existed before, so this stays a loud error rather than
    a removal or a no-op.

`Class` is the unsuffixed display name as a binary; `Selector` is an atom or a
binary (an atom is converted to a binary so the comparison matches the entry's
recorded selector). An entry of a whole class has `selector = undefined`; pass its
kind (`'new-class'`, `'class-def'`, `'remove-class'` or `'rename-class'`, or the
binary) to reach it. Each kind names only its own entries: when a class was removed
and another was then created with its name, both are pending, and undoing one must
not pick the other.

`find_revert_target/2` matches candidates on `(Class, Selector)` only — the
highest-seq active candidate wins regardless of side. Use `find_revert_target/3`
with an explicit `Side` (ADR 0112) when the caller knows which side it
means to revert: same-selector instance/class-side entries (e.g. an instance-side
patch and a later class-side `'remove-method'` entry for the same selector name)
are otherwise indistinguishable by `(Class, Selector)` alone, and the wrong one —
whichever has the higher `seq` — would be selected.
""".
-spec find_revert_target(binary(), atom() | binary()) ->
    {ok, binary(), entry()}
    | {remove, entry()}
    | {reinstall_class, binary(), entry()}
    | {redefine_class, binary(), entry()}
    | {revert_trials, [entry(), ...]}
    | {revert_rename, entry()}
    | restore_class
    | {error, no_entry | no_prev_source}.
find_revert_target(Class, Selector) ->
    find_revert_target(Class, Selector, undefined).

-doc """
Like `find_revert_target/2`, but restricts candidates to the given `Side`
(`instance` | `class`) when it is not `undefined` (ADR 0112). Side is
resolved per-entry via `entry_side/1`, so it matches both a `'remove-method'`
entry's explicit `side` field and a legacy `instance`/`class`-kind patch's
`kind`-derived side. Passing `undefined` reproduces `find_revert_target/2`'s
side-agnostic behavior (used by callers, such as `revert_method/2`'s
`(Class, Selector)`-only surface, that have no side information to give).
""".
-spec find_revert_target(binary(), atom() | binary(), side() | undefined) ->
    {ok, binary(), entry()}
    | {remove, entry()}
    | {reinstall_class, binary(), entry()}
    | {redefine_class, binary(), entry()}
    | {revert_trials, [entry(), ...]}
    | {revert_rename, entry()}
    | restore_class
    | {error, no_entry | no_prev_source}.
find_revert_target(Class, Selector, Side) when is_binary(Class) ->
    SelectorBin = revert_selector_binary(Selector),
    Matching = lists:filter(
        fun(E) ->
            E#entry.class =:= Class andalso
                names_target(SelectorBin, E) andalso
                (Side =:= undefined orelse entry_side(E) =:= Side) andalso
                (not E#entry.prior_epoch) andalso
                (not E#entry.orphan) andalso
                (not E#entry.flushed)
        end,
        entries()
    ),
    case lists:reverse(lists:keysort(#entry.seq, without_undone(Matching))) of
        [] ->
            {error, no_entry};
        [#entry{kind = 'new-class'} = Entry | _] ->
            %% Reverting a new-class creation removes the class.
            {remove, Entry};
        [#entry{kind = 'remove-class'} = Entry | _] ->
            %% Reverting a class removal recompiles and reinstalls the whole
            %% class from its recorded prior source (ADR 0113). If
            %% the recorded `prev_source_ref` body is unreadable (ChangeLog
            %% rotation pruned `sources/`, or a rare fs race), fall back to
            %% the class's own on-disk file — mirroring the modify path's
            %% `recover_prev_from_disk/1`, but simpler: a class removal has no
            %% byte span to resolve, so a direct whole-file read suffices, and
            %% it IS the pre-removal body whenever the removal itself was
            %% never flushed (the only case reachable here — a flushed entry
            %% is inactive and never becomes a candidate above).
            case read_prev_source_body(Entry) of
                {ok, Body} -> {reinstall_class, Body, Entry};
                {error, _} -> recover_class_prev_from_disk(Entry)
            end;
        [#entry{kind = Kind} = Entry | _] when
            Kind =:= 'rename-class'; Kind =:= 'rename-method'
        ->
            %% ADR 0114: a multi-site target — the caller rewrites
            %% every one of `Entry`'s own `sites` back to its own recorded
            %% `prev_source_ref`, so there is no single `PrevBody` for this
            %% function to resolve the way the modify/reinstall-class arms
            %% above do.
            {revert_rename, Entry};
        [#entry{kind = 'class-def', source_file = File} = Entry | _] when is_binary(File) ->
            %% The header and fields of a class that kept its methods and its file
            %% (BT-6973): the caller puts the recorded definition back.
            case read_prev_source_body(Entry) of
                {ok, Body} -> {redefine_class, Body, Entry};
                {error, _} -> {error, no_prev_source}
            end;
        [#entry{kind = 'class-def'} | _] ->
            %% A whole new text replaced the class.
            restore_class;
        [Entry | _] = Newest ->
            Target = shadow_key(Entry),
            Same = [E || E <- Newest, shadow_key(E) =:= Target],
            case lists:splitwith(fun(E) -> E#entry.intent =:= ephemeral end, Same) of
                {[_ | _] = Trials, [_Saved | _]} -> {revert_trials, Trials};
                {Trials, _} -> before_trials(Trials, method_before(Entry))
            end
    end.

%% No edit of the method is saved under the trials. A trial over a rename goes back to
%% the text that the rename left, which its entry has. A class without a file has its own
%% text to go back to, and nothing is saved again: the trials are only thrown away.
before_trials([], Before) ->
    Before;
before_trials([_ | _] = Trials, {error, no_prev_source}) ->
    {revert_trials, Trials};
before_trials([#entry{class = Class} | _] = Trials, Before) ->
    case beamtalk_repl_loader_changelog_entries:class_source_file(Class) of
        nil -> {revert_trials, Trials};
        _File -> Before
    end.

%% The state of a method before the edit `Entry` records.
-spec method_before(entry()) ->
    {ok, binary(), entry()} | {remove, entry()} | {error, no_prev_source}.
method_before(#entry{intent = ephemeral, selector = <<_/binary>>} = Trial) ->
    %% What a trial recorded is the file's text when it was made. A flush leaves the
    %% trial and writes what was saved under it, so the file says what is saved now.
    case pending_rename_before(Trial) =:= undefined andalso method_in_file(Trial) of
        {ok, Body} -> {ok, Body, Trial};
        absent -> {remove, Trial};
        _ -> recorded_before(Trial)
    end;
method_before(Entry) ->
    recorded_before(Entry).

%% The method of `Entry` in the file that its class has now.
-spec method_in_file(entry()) -> {ok, binary()} | absent | unknown.
method_in_file(#entry{class = Class, selector = Selector} = Entry) ->
    maybe
        File = <<_/binary>> ?= beamtalk_repl_loader_changelog_entries:class_source_file(Class),
        {ok, Source} ?= current_source(File),
        {ok, _Span, Body} ?=
            beamtalk_compiler:resolve_method_span(Source, Class, Selector, entry_side(Entry)),
        {ok, Body}
    else
        {error, selector_not_found, _} -> absent;
        _ -> unknown
    end.

-spec recorded_before(entry()) ->
    {ok, binary(), entry()} | {remove, entry()} | {error, no_prev_source}.
recorded_before(#entry{prev_absent = true} = Entry) ->
    {remove, Entry};
recorded_before(#entry{prev_source_ref = undefined} = Entry) ->
    %% No recorded prior body. Either the method existed on disk before
    %% the patch (a modify, whose unflushed disk body IS its pre-patch
    %% body — resilience for entries predating source attribution), or it
    %% is a brand-new method (an *add*, whose pre-patch state is "absent"
    %% → revert = removal). recover_prev_from_disk/1 tells them
    %% apart.
    recover_prev_from_disk(Entry);
recorded_before(Entry) ->
    case read_prev_source_body(Entry) of
        {ok, Body} -> {ok, Body, Entry};
        {error, _} -> recover_prev_from_disk(Entry)
    end.

-doc """
What the newest unsaved edit of a method recorded about the method before it, while that
still holds: the class was not defined anew since, and no rename changed the method.
`unknown` when there is no such edit, or it recorded nothing (BT-6989).
""".
-spec recorded_text_before(binary(), binary(), side()) -> {ok, binary()} | absent | unknown.
recorded_text_before(Class, Selector, Side) ->
    case edits_since_defined(Class, Selector, Side) of
        [] ->
            unknown;
        [Newest | _] ->
            case beamtalk_workspace_renamed_text:renames_after(Newest, active_entries()) of
                [] -> recorded_text_before(Newest);
                [_ | _] -> unknown
            end
    end.

-spec recorded_text_before(entry()) -> {ok, binary()} | absent | unknown.
recorded_text_before(#entry{prev_absent = true}) ->
    absent;
recorded_text_before(Entry) ->
    case read_prev_source_body(Entry) of
        {ok, _} = Found -> Found;
        {error, _} -> unknown
    end.

-doc """
The unsaved edits of a method, newest first, since its class was last created, renamed,
removed or replaced as a whole.
""".
-spec edits_since_defined(binary(), binary(), side()) -> [entry()].
edits_since_defined(Class, Selector, Side) ->
    NewestFirst = lists:reverse(lists:keysort(#entry.seq, active_entries())),
    SinceDefined = lists:takewhile(fun(E) -> not defines(E, Class) end, NewestFirst),
    [
        E
     || E <- SinceDefined,
        E#entry.class =:= Class,
        E#entry.selector =:= Selector,
        E#entry.kind =/= 'rename-method',
        entry_side(E) =:= Side
    ].

-doc """
The entries of `NewestFirst`, all of one class, that still describe it: without those from
before its file was loaded. `HadFile` says whether the class had a file just after them.

A load makes no entry, and leaves what was done without a file pending. It shows in that the
class had no file at one entry and had one at the next, or just before it. An edit made while
the class had a file is kept even when the file was loaded since: it still waits for a flush.
Whoever asks what a method or a class was at some entry has to go by these, not by all that
is pending.
""".
-spec since_loaded([entry()], boolean() | unknown) -> [entry()].
since_loaded([], _HadFile) ->
    [];
since_loaded([Entry | Older], HadFile) ->
    case had_file(Entry) of
        false when HadFile =:= true -> [];
        %% A whole new definition that took the class's file away: it had one before.
        false when Entry#entry.undo_source_file =/= undefined ->
            [Entry | since_loaded(Older, true)];
        unknown ->
            [Entry | since_loaded(Older, HadFile)];
        Had ->
            [Entry | since_loaded(Older, Had)]
    end.

-doc "Whether its class had a file when an entry was made, if the entry says so.".
-spec had_file(entry()) -> boolean() | unknown.
had_file(#entry{kind = Kind}) when
    Kind =:= 'rename-class'; Kind =:= 'rename-method'; Kind =:= 'new-class'
->
    %% A rename is an entry of every class that it rewrote.
    unknown;
had_file(#entry{source_file = <<_/binary>>}) ->
    true;
had_file(#entry{not_flushable_reason = Reason}) when
    Reason =:= <<"dynamic">>; Reason =:= <<"stdlib">>; Reason =:= <<"no-source-file">>
->
    false;
had_file(#entry{prev_absent = true}) ->
    unknown;
had_file(#entry{not_flushable_reason = <<_/binary>>}) ->
    %% It could not be read, or is not of the project.
    true;
had_file(_Entry) ->
    unknown.

-spec defines(entry(), binary()) -> boolean().
defines(#entry{kind = 'class-def', source_file = File, class = Class}, Class) ->
    File =:= undefined;
defines(#entry{kind = Kind, class = Name, old_class = OldName}, Class) ->
    lists:member(Kind, ['new-class', 'remove-class', 'rename-class']) andalso
        lists:member(Class, [Name, OldName]).

-doc """
Whether a rename rewrote the class, which it names, or one of `Files`: the class may
have had another name then.
""".
-spec rewrote(entry(), binary(), [binary()]) -> boolean().
rewrote(#entry{sites = undefined}, _Class, _Files) ->
    false;
rewrote(#entry{sites = Sites}, Class, Files) ->
    lists:any(fun(Site) -> is_site_of(Site, Class, Files) end, Sites).

is_site_of(#{class := Class}, Class, _Files) -> true;
is_site_of(#{source_file := File}, _Class, Files) -> lists:member(File, Files);
is_site_of(_NoFile, _Class, _Files) -> false.

%% Whether a revert selector names `Entry`. An entry of a whole class stores no
%% selector, so its kind names it. Several kinds can be pending for one class name
%% (a class is removed, then another is created with its name), and none of them
%% may stand in for another.
-spec names_target(binary(), entry()) -> boolean().
names_target(KindBin, #entry{kind = Kind, selector = undefined}) ->
    atom_to_binary(Kind, utf8) =:= KindBin;
names_target(SelectorBin, #entry{selector = Selector}) ->
    Selector =:= SelectorBin.

-doc """
`Entries` without the edits made after a pending rename that were undone since
(BT-6910): there is nothing left to undo in them, so an undo goes on to the rename.
""".
-spec without_undone([entry()]) -> [entry()].
without_undone(Entries) ->
    Keyed = with_shadow_keys(Entries),
    Undone = [{Key, E#entry.seq} || {Key, E} <- Keyed, is_undone_after_rename(E)],
    [
        E
     || {EKey, E} <- Keyed,
        not lists:any(fun({Key, Seq}) -> Key =:= EKey andalso Seq >= E#entry.seq end, Undone)
    ].

%% Undoing an edit records one more, which leaves the method as the rename left it.
-spec is_undone_after_rename(entry()) -> boolean().
is_undone_after_rename(#entry{after_rename = undefined}) ->
    false;
is_undone_after_rename(#entry{kind = 'remove-method'}) ->
    false;
is_undone_after_rename(Entry) ->
    case edit_bodies(Entry) of
        {ok, Body, Body} -> true;
        _ -> false
    end.

-doc """
The text a method edit replaces (empty for a new method) and the text it puts there.
""".
-spec edit_bodies(entry()) -> {ok, binary(), binary()} | error.
edit_bodies(#entry{prev_source_ref = PrevRef} = Entry) ->
    Prev =
        case PrevRef of
            undefined -> {ok, <<>>};
            _ -> read_prev_source_body(Entry)
        end,
    case {Prev, read_source_body(Entry)} of
        {{ok, Old}, {ok, New}} -> {ok, Old, New};
        _ -> error
    end.

-doc """
Whether the file of an edit already says what the edit would write there. Not known, and so
`false`, for an edit made after a rename that the file does not have yet.
""".
-spec is_in_file(entry()) -> boolean().
is_in_file(#entry{kind = 'remove-method'} = Entry) ->
    pending_rename_before(Entry) =:= undefined andalso method_in_file(Entry) =:= absent;
is_in_file(Entry) ->
    pending_rename_before(Entry) =:= undefined andalso
        beamtalk_workspace_changelog_views:is_clean(Entry).

%% Reconstruct a method's pre-patch state from its on-disk source file when no
%% `prev_source' was recorded. Distinguishes a *modify* (the selector exists on
%% disk → return its current body as the body to re-install) from an *add* (the
%% selector is absent on disk, or the class has no on-disk source → revert is a
%% removal). Returns:
%%
%%   - `{ok, Body, Entry}'  — modify: re-install the recovered prior body.
%%   - `{remove, Entry}'    — add: remove the just-added method.
%%   - `{error, no_prev_source}' — modify whose prior body is genuinely
%%     unrecoverable: the file can't be read, the span no longer resolves, or
%%     the selector is absent but the entry recorded a `prev_source_ref' (so it
%%     was definitively a modify, not an add); never silently delete it.
%%
%% Invariant + limit: the on-disk body returned for a modify is the true
%% pre-patch body only while the entry is unflushed AND the file has not been
%% edited externally (VSCode/git) since the patch. The normal-flow entries that
%% *do* record `prev_source' don't reach here; this is a
%% best-effort fallback. A later flush still runs its own byte-span/prev_source
%% conflict check before writing.
-spec recover_prev_from_disk(entry()) ->
    {ok, binary(), entry()} | {remove, entry()} | {error, no_prev_source}.
recover_prev_from_disk(#entry{after_rename = Seq} = Entry) when Seq =/= undefined ->
    %% BT-6910: the file still has the text from before the rename, which says
    %% nothing about this edit. Only a flushable entry was compared with the renamed
    %% text: without a previous text it is a new method. For any other it is unknown.
    case Entry of
        #entry{flushable = true, prev_source_ref = undefined} -> {remove, Entry};
        _ -> {error, no_prev_source}
    end;
recover_prev_from_disk(
    #entry{source_file = File, class = Class, selector = Selector} = Entry
) when
    is_binary(File), is_binary(Selector)
->
    %% `resolve_method_span/4` only accepts `instance` | `class` for `Side`; the
    %% entry's raw `kind` can be `'remove-method'` (ADR 0112), which
    %% would always fail with `bad_argument` here. `entry_side/1` normalises
    %% both the legacy `instance`/`class`-kind shape and the explicit `side`
    %% field a `'remove-method'` entry carries.
    Side = entry_side(Entry),
    case current_source(File) of
        {ok, DiskSource} ->
            case beamtalk_compiler:resolve_method_span(DiskSource, Class, Selector, Side) of
                {ok, _Span, PrevBody} ->
                    %% Selector present on disk → a modify; re-install the body.
                    {ok, PrevBody, Entry};
                {error, selector_not_found, _} ->
                    %% The file exists but the selector is absent. Disambiguate
                    %% add-vs-modify by whether the entry recorded a prior body:
                    case Entry#entry.prev_source_ref of
                        undefined ->
                            %% No recorded prior body AND absent on disk → a
                            %% brand-new method added live; its pre-patch state
                            %% is "absent", so revert removes it.
                            %%
                            %% Residual ambiguity (accepted, unavoidable): an
                            %% older *modify* entry recorded before prev_source_ref
                            %% tracking also carries no prev_source_ref, so if its
                            %% method was externally removed from the file (git
                            %% restore / editor revert) AFTER the live patch, we
                            %% cannot tell it apart from an add and will treat
                            %% revert as a removal. Normal-flow entries record
                            %% prev_source_ref and never reach this branch.
                            {remove, Entry};
                        _Ref ->
                            %% The entry DID record a prev_source_ref — it is
                            %% definitively a *modify*; we only reached the disk
                            %% probe because the body file was unreadable
                            %% (rotation/cleanup/fs issue). The selector being
                            %% absent on disk now does NOT make it an add — never
                            %% silently delete a method the user only modified.
                            {error, no_prev_source}
                    end;
                _ ->
                    %% Any other resolution failure (ambiguous / parse error /
                    %% file advanced) leaves the prior body genuinely
                    %% unrecoverable — refuse loudly rather than delete.
                    {error, no_prev_source}
            end;
        {error, _} ->
            %% The recorded source file can no longer be read (deleted, moved,
            %% permissions). A modify whose prior body cannot be recovered must
            %% NOT be silently deleted — surface a loud error.
            {error, no_prev_source}
    end;
recover_prev_from_disk(_Entry) ->
    %% No on-disk source attribution (dynamic / source-less class), or any other
    %% shape we cannot resolve against disk. We cannot positively distinguish an
    %% *add* from a *modify* here — there is no `prev_source` and no file to probe
    %% for the selector — so refuse loudly rather than risk deleting a method that
    %% existed before the patch (never a silent delete). Positive
    %% add evidence only comes from `selector_not_found` against a readable source
    %% file (handled above), which is the new-method-on-a-project-class case the
    %% LiveView add-revert flow produces.
    {error, no_prev_source}.

-doc """
Fallback for a `'remove-class'` entry (ADR 0113) whose recorded
`prev_source_ref` body could not be read via `read_prev_source_body/1` — the
ChangeLog's bounded ring (`?MAX_ENTRIES`) rotated `sources/` before the
revert happened, or a rare fs race. Unlike a method's
`recover_prev_from_disk/1`, there is no span to resolve: the class's own
recorded `sourceFile`, read whole-file, IS the pre-removal body whenever the
removal itself was never flushed — the only case that reaches
`find_revert_target/3`'s `'remove-class'` branch at all (a flushed entry is
inactive and never becomes a candidate).

Returns `{error, no_prev_source}` — never a silent no-op — when the entry has
no recorded `sourceFile` (a dynamically-defined class, nothing on disk to
begin with) or the file can no longer be read (deleted/moved/permissions).
""".
-spec recover_class_prev_from_disk(entry()) ->
    {reinstall_class, binary(), entry()} | {error, no_prev_source}.
recover_class_prev_from_disk(#entry{source_file = File} = Entry) when is_binary(File) ->
    case file:read_file(File) of
        {ok, Body} -> {reinstall_class, Body, Entry};
        {error, _} -> {error, no_prev_source}
    end;
recover_class_prev_from_disk(_Entry) ->
    {error, no_prev_source}.

%% Normalise the selector argument: callers may pass an atom or a binary.
-spec revert_selector_binary(atom() | binary()) -> binary().
revert_selector_binary(Sel) when is_binary(Sel) -> Sel;
revert_selector_binary(Sel) when is_atom(Sel) -> atom_to_binary(Sel, utf8).

%% For each `(class, selector, side)` target, the seq of the most-recent
%% *active* entry — the "survivor" that `Workspace flush` would apply and that
%% the pending-changes view shows. Every other active entry for the same
%% target is *shadowed*: an older patch (or a patch superseded by a revert,
%% since a revert is itself a patch — ADR 0082 "Undo") that newer state
%% replaced. Flush's `shadow_duplicates/1` uses the same `shadow_key/1`
%% (BT-4859), so the displayed dirty set matches what flush actually writes. Inactive entries (prior-epoch / orphan / flushed) never
%% survive and never shadow.
%%
%% Keyed on `(class, selector, side)`, not just `(class, selector)` (ADR 0112's
%% required fix to ADR 0082's shipped shadow key): an instance-side patch of
%% `Counter >> #foo` and a class-side `Counter class removeSelector: #foo`
%% share `(class, selector)` but target different method tables and must not
%% shadow each other.
-spec survivor_seqs([#entry{}]) -> #{shadow_key() => non_neg_integer()}.
survivor_seqs(Entries) ->
    lists:foldl(
        fun({Key, E}, Acc) ->
            case Acc of
                #{Key := Max} when Max >= E#entry.seq -> Acc;
                _ -> Acc#{Key => E#entry.seq}
            end
        end,
        #{},
        with_shadow_keys([E || E <- Entries, is_active(E)])
    ).

%% The `(class, selector, side)` shadow-key tuple for `E` — shared by
%% `survivor_seqs/1`, `entry_to_value/2` and flush's `shadow_duplicates/1` so all agree on what shadows what.
%%
%% Whole-class-level entries (`'new-class'`, `'class-def'`, `'remove-class'`)
%% carry no `selector`, so without a tie-breaker they would all collide on
%% the same `(class, undefined, undefined)` key. Concretely: a `'class-def'`
%% redefinition that a flush does not write (`flushable: false`) of a class whose
%% `'new-class'` creation (flushable, still pending) has not yet been
%% flushed would win the shadow slot by seq and mark the `'new-class'` entry
%% `shadowed`, hiding the entry `Workspace flush` actually acts on from the
%% CHANGES dock's pending view — the dock would show only the non-flushable
%% edit, silently misrepresenting what flush is about to write. Keying on
%% `kind` too for selector-less entries keeps `'new-class'`/`'class-def'`/
%% `'remove-class'` in separate shadow buckets so each stays independently
%% visible.
%%
%% A rename is never shadowed and shadows nothing (BT-6910): it moves a method and
%% rewrites its senders, so an edit of the method does not replace it, and it does
%% not replace an edit. An edit made after a rename (`after_rename`) is a
%% target of its own while that rename is pending: it applies to the renamed file, so it
%% neither replaces nor is replaced by an edit of the same selector made before the rename.
%%
%% The class is not its name alone (`class_key/1`, BT-7156): once a class is renamed or
%% removed, another one can take its name while that is pending.
-type shadow_key() ::
    {class_key(), binary() | undefined, side() | undefined}
    | {class_key(), undefined, kind()}
    | {class_key(), undefined, kind(), {after_rename, non_neg_integer()}}
    | {class_key(), binary(), side() | undefined, {after_rename, non_neg_integer()}}
    | {rename, non_neg_integer()}
    | {file, binary() | undefined}.
-type class_key() :: binary() | {binary(), {name_lost_by, non_neg_integer()}}.
-spec shadow_key(entry()) -> shadow_key().
shadow_key(#entry{} = E) ->
    shadow_key(E, name_takers()).

-doc """
Entries with their `shadow_key/1`. For many entries at once this reads the log's renames and
removals only once.
""".
-spec with_shadow_keys([entry()]) -> [{shadow_key(), entry()}].
with_shadow_keys(Entries) ->
    Takers = name_takers(),
    [{shadow_key(E, Takers), E} || E <- Entries].

-spec shadow_key(entry(), [entry()]) -> shadow_key().
shadow_key(#entry{kind = file, source_file = File}, _Takers) ->
    {file, File};
shadow_key(E, Takers) ->
    case {beamtalk_workspace_kinds:rename(E#entry.kind), E#entry.selector} of
        {none, undefined} ->
            case pending_rename_before(E) of
                undefined -> {class_key(E, Takers), undefined, E#entry.kind};
                Seq -> {class_key(E, Takers), undefined, E#entry.kind, {after_rename, Seq}}
            end;
        {none, Selector} ->
            method_shadow_key(
                class_key(E, Takers), Selector, entry_side(E), pending_rename_before(E)
            );
        {_Rename, _} ->
            {rename, E#entry.seq}
    end.

%% The newest rename that still has to be written before the edit. Once there is none, the
%% edit applies to the file like any other, and a later edit of the same method replaces it.
-spec pending_rename_before(entry()) -> non_neg_integer() | undefined.
pending_rename_before(#entry{after_rename = undefined}) ->
    undefined;
pending_rename_before(Entry) ->
    case beamtalk_workspace_renamed_text:renames_before(Entry, durable_pending()) of
        [] -> undefined;
        Renames -> (lists:last(Renames))#entry.seq
    end.

%% The class an entry is about: its name, and the rename or removal that has taken the name
%% from it, if there is one. A written one counts too: an edit that no flush can write is
%% still pending after it. One that is undone doesn't, nor does a rename whose class was
%% renamed back.
-spec class_key(entry(), [entry()]) -> class_key().
class_key(#entry{class = Class} = Entry, Takers) ->
    case name_lost_by(Entry, Takers) of
        undefined -> Class;
        #entry{seq = Seq} -> {Class, {name_lost_by, Seq}}
    end.

-spec name_lost_by(entry(), [entry()]) -> entry() | undefined.
name_lost_by(#entry{kind = 'remove-class'} = Entry, _Takers) ->
    Entry;
name_lost_by(#entry{class = Class, seq = Seq} = Entry, Takers) ->
    %% Only what is pending can be confused with an edit of a newer class.
    maybe
        true ?= is_active(Entry),
        Events = name_events(Seq, infinity, Takers),
        [First | _] ?= [E || E <- Events, name_lost(E) =:= Class],
        case follow_name(Class, Events) of
            {Class, Removal} -> Removal;
            _ -> First
        end
    else
        _ -> undefined
    end.

%% The class renames and removals in the log. The others are not copied out of the
%% table: which class an entry is about is asked often.
-spec name_takers() -> [entry()].
name_takers() ->
    names_changed(['rename-class', 'remove-class']).

%% The entries of these kinds in the log.
-spec names_changed([kind()]) -> [entry()].
names_changed(Kinds) ->
    Kind = {element, #entry.kind, '$1'},
    IsOne = list_to_tuple(['orelse' | [{'=:=', Kind, K} || K <- Kinds]]),
    case ets:info(?ETS_TABLE, id) of
        undefined -> [];
        _ -> ets:select(?ETS_TABLE, [{{'_', '$1'}, [IsOne], ['$1']}])
    end.

%% What took a name from a class after entry `Seq` and before `Until`, oldest first: the
%% renames and removals that were not undone.
-spec name_events(non_neg_integer(), non_neg_integer() | infinity, [entry()]) -> [entry()].
name_events(Seq, Until, All) ->
    lists:keysort(#entry.seq, [
        E
     || #entry{kind = Kind, seq = S, cancelled = false, prior_epoch = false} = E <- All,
        Kind =:= 'rename-class' orelse Kind =:= 'remove-class',
        E#entry.class =/= E#entry.old_class,
        S > Seq,
        %% An atom is greater than any number.
        S < Until
    ]).

-spec name_lost(entry()) -> binary() | undefined.
name_lost(#entry{kind = 'rename-class', old_class = Old}) -> Old;
name_lost(#entry{kind = 'remove-class', class = Class}) -> Class;
name_lost(#entry{}) -> undefined.

-doc """
Whether an entry is about the class that has the name `Class` now, or had it last. An entry
from before a pending rename is about the renamed class: a class that took the old
name since has nothing to do with it.
""".
-spec is_of_class(entry(), binary()) -> boolean().
is_of_class(#entry{class = Class} = Entry, Class) ->
    case name_lost_by(Entry, name_takers()) of
        #entry{kind = 'rename-class'} -> false;
        _ -> true
    end;
is_of_class(_Entry, _Class) ->
    false.

-doc """
The name that the class of an entry has now, or had last: the entry keeps the one from when
it was made.
""".
-spec current_class(entry()) -> binary().
current_class(Entry) ->
    name_until(infinity, Entry, name_takers()).

-doc """
The old names that unsaved renames took away, each with the name its class has now: what a
file means that still says the old one. Not of a class that was removed since, or renamed
back. Of several classes that had the name, it is the last one whose file has it: a class
that only got it from an unsaved change, such as a rename, or that was typed at the prompt, is
no class a file means by it.
""".
-spec renamed_classes() -> [{binary(), binary()}].
renamed_classes() ->
    Changes = names_changed(['new-class', 'rename-class', 'remove-class', 'class-def']),
    Renames = [
        {file_name(Rename, Changes) =:= Old, Seq, Old, Current}
     || #entry{kind = 'rename-class', class = New, old_class = Old, seq = Seq} = Rename <-
            Changes,
        is_active(Rename),
        Later <- [name_events(Seq, infinity, Changes)],
        {Current, undefined} <- [follow_name(New, Later)],
        Current =/= Old,
        not lists:any(fun(E) -> took_file_name(E, Old, Changes) end, Later)
    ],
    %% The last one of a name stays: a class that a file has under it, if there is one.
    maps:to_list(maps:from_list([{Old, New} || {_, _, Old, New} <- lists:sort(Renames)])).

%% Whether `Entry` took the name `Name` from a class that a file has under that name.
-spec took_file_name(entry(), binary(), [entry()]) -> boolean().
took_file_name(#entry{kind = Kind} = Entry, Name, Changes) ->
    name_lost(Entry) =:= Name andalso
        (Kind =:= 'remove-class' orelse is_active(Entry)) andalso
        file_name(Entry, Changes) =:= Name.

%% The name that the files have for the class that lost its name by `Taker`: the one from before
%% its unsaved renames. `undefined` for a class without a file: a new one that isn't written, or
%% one that was typed at the prompt.
-spec file_name(entry(), [entry()]) -> binary() | undefined.
file_name(#entry{seq = Until} = Taker, Changes) ->
    Name = name_lost(Taker),
    Of = [
        E
     || #entry{seq = Seq, cancelled = false, prior_epoch = false} = E <- Changes,
        Seq < Until,
        E#entry.class =:= Name orelse name_lost(E) =:= Name
    ],
    {Definitions, Names} = lists:partition(fun(E) -> E#entry.kind =:= 'class-def' end, Of),
    case lists:reverse(lists:keysort(#entry.seq, Names)) of
        [#entry{kind = Kind, class = Name} = Last | _] when Kind =/= 'remove-class' ->
            case {is_active(Last), Kind} of
                {false, _} -> Name;
                {true, 'new-class'} -> undefined;
                {true, 'rename-class'} -> file_name(Last, Changes)
            end;
        Lost ->
            %% Whatever took the name since came without an entry: from a file, or typed.
            Since = lists:max([0 | [E#entry.seq || E <- Lost]]),
            case
                was_in_file(Taker) orelse
                    lists:any(fun(E) -> E#entry.seq > Since andalso was_in_file(E) end, Definitions)
            of
                true -> Name;
                false -> undefined
            end
    end.

%% Whether a file has had the class until this change. A definition typed at the prompt cuts a
%% class loose from its file, which says its name all the same.
-spec was_in_file(entry()) -> boolean().
was_in_file(#entry{kind = 'rename-class', old_path = Path}) ->
    Path =/= undefined;
was_in_file(#entry{undo_source_file = File} = Entry) ->
    File =/= undefined orelse had_file(Entry) =/= false.

-spec method_shadow_key(
    class_key(), binary(), side() | undefined, non_neg_integer() | undefined
) -> shadow_key().
method_shadow_key(Class, Selector, Side, undefined) -> {Class, Selector, Side};
method_shadow_key(Class, Selector, Side, Seq) -> {Class, Selector, Side, {after_rename, Seq}}.

%%% ----------------------------------------------------------------------------
%%% Per-site shadow-detection key (ADR 0114)
%%% ----------------------------------------------------------------------------

-ifdef(TEST).
-doc """
Per-site shadow-detection keys for `Entry` (ADR 0114).

Every existing kind targets exactly one file, so `shadow_key/1`'s single
tuple already identifies "what does this entry patch" unambiguously — that
is exactly the "does a newer edit replace this entry for the same
`(class, selector, side)` (or whole-class) target" dirty-view question
`survivor_seqs/1` answers. A `'rename-class'`/`'rename-method'` entry's
`sites` list breaks the one-entry-one-target assumption underneath that
question: renaming `Counter` might rewrite a reference inside `widget.bt`,
and an *unrelated*, independently issued rename of `Widget` might also
rewrite a (different) reference inside that very same file. Whole-entry
keying cannot express "does a newer edit's rewritten location overlap this
older edit's rewritten location" — that question needs a key per rewritten
location, not per entry.

Returns one key per site for `'rename-class'`/`'rename-method'` — a `null`
site (the dynamic-class case, ADR 0114 § ChangeLog schema) is skipped, since
there is no location to key — and a single-element list wrapping
`shadow_key/1`'s existing tuple for every other kind, so a caller folding
over "every target this entry touches" needs no kind-specific branch.
`candidate_sites` are never included: they are never rewritten (ADR 0114),
so they have no shadow-detection role.

Each site's key also carries the entry's own rename identity —
`class`/`old_class` for `'rename-class'`; `class`/`selector`/`old_selector`/
`side` for `'rename-method'` — alongside the site's own `sourceFile`/`span`,
so two independent renames that happen to touch the same file are never
conflated into a false shadow relationship purely because they share a
file: only a genuinely repeated edit of the *same* rename at the *same*
location collides.

Compiled in test builds only (BT-4903): no production caller yet. Not
yet wired into `survivor_seqs/1`/the `ChangeEntry` `shadowed`
flag — `'rename-class'`/`'rename-method'` flush and dirty-view integration
is out of scope here (schema only).
""".
-spec target_key(entry()) -> [term()].
target_key(#entry{kind = 'rename-class'} = E) ->
    [
        {'rename-class', E#entry.class, E#entry.old_class, site_location(S)}
     || S <- sites_or_empty(E), S =/= undefined
    ];
target_key(#entry{kind = 'rename-method'} = E) ->
    [
        {'rename-method', E#entry.class, E#entry.selector, E#entry.old_selector, entry_side(E),
            site_location(S)}
     || S <- sites_or_empty(E), S =/= undefined
    ];
target_key(E) ->
    [shadow_key(E)].
-endif.

-ifdef(TEST).
-spec sites_or_empty(#entry{}) -> [site() | undefined].
sites_or_empty(#entry{sites = undefined}) -> [];
sites_or_empty(#entry{sites = Sites}) -> Sites.

-spec site_location(site()) -> {binary() | undefined, span() | undefined}.
site_location(#{source_file := SourceFile, span := Span}) ->
    {SourceFile, Span}.
-endif.

-doc """
Fold per-site flushability verdicts into the single `flushable`/
`not_flushable_reason` pair a `'rename-class'`/`'rename-method'` ChangeEntry
records (ADR 0114 § ChangeLog schema): `true` iff every entry in `sites` is
flushable, `false` with the first non-flushable site's reason otherwise.
`candidate_sites` are never consulted — flush never writes them, so a
candidate site being e.g. a stdlib sender must never block an otherwise
clean rename (ADR 0114 explicitly calls this out: "a single incidental
stdlib candidate sender would leave the whole rename stuck forever").

Callers classify each site themselves before folding — reusing
`beamtalk_repl_loader_changelog_entries:classify_source_file/1`/`no_source_reason/1` exactly
as the single-file kinds already do (ADR 0112), rather than this module
re-deriving that classification, which would duplicate it: this module has
no class-registry access, and a bare `sourceFile` cannot distinguish
"stdlib" from "dynamic" the way a class name can (`no_source_reason/1`
needs `code:which/1` on the class's own module).

Order matters only for which reason is reported when several sites
disagree: the first non-flushable entry in `Classifications` wins, so
callers should classify sites in the same order they appear in `sites`
(definition/declaration site first) for a deterministic, sites[0]-first
reason.
""".
-spec sites_flushable([flushable | {not_flushable, binary()}]) ->
    {boolean(), binary() | undefined}.
sites_flushable(Classifications) ->
    case
        lists:filtermap(
            fun
                (flushable) -> false;
                ({not_flushable, Reason}) -> {true, Reason}
            end,
            Classifications
        )
    of
        [] -> {true, undefined};
        [Reason | _] -> {false, Reason}
    end.

%%% ----------------------------------------------------------------------------
%%% Entry accessors
%%% ----------------------------------------------------------------------------
%%% The entry() type is opaque; these accessors are the supported way to read a
%%% ChangeEntry's fields (consumed by later phases and by tests).

-spec entry_seq(entry()) -> non_neg_integer().
entry_seq(#entry{seq = V}) -> V.

-doc """
The workspace epoch `Entry` was appended in (ADR 0113).

Used, together with `entry_seq/1`, to name the same-filesystem staging path
for a `'remove-class'` entry's Phase A rename (`<file>.tmp-delete-<epoch>-<seq>`)
so a resumed flush can tell "this entry's own prior attempt already staged the
delete and crashed before the unlink" apart from "something else deleted the
file externally" — see `beamtalk_workspace_flush`'s delete-atomicity docs.
""".
-spec entry_epoch(entry()) -> non_neg_integer().
entry_epoch(#entry{epoch = V}) -> V.

-spec entry_class(entry()) -> binary().
entry_class(#entry{class = V}) -> V.

-spec entry_selector(entry()) -> binary() | undefined.
entry_selector(#entry{selector = V}) -> V.

-spec entry_kind(entry()) -> kind().
entry_kind(#entry{kind = V}) -> V.

-doc """
Every atom `kind()` admits, exactly matching that type's literal union above
— the single runtime-introspectable source of truth for the wire-string
conformance corpus (`runtime/apps/beamtalk_workspace/test/fixtures/
flush_file_kind_wire_corpus.json`) that pins the Rust LSP consumer's
`FlushFileKind::from_wire` (`crates/beamtalk-lsp/src/runtime.rs`) to this
module's `kind()` domain: `beamtalk_workspace_changelog_tests` asserts this
list's `atom_to_binary` image equals the corpus's wire-string set exactly (so
adding, removing, or renaming a `kind()` alternative without updating this
function — the two are directly adjacent, unlike the corpus in a different
app's test tree — fails a fast, obvious Erlang test), and the Rust side
asserts `from_wire` against the same corpus in
`FlushFileKind::from_wire`'s own test module. Neither side hand-derives the
other's expected values — both are pinned to the shared file.
""".
-spec known_entry_kinds() -> [kind()].
known_entry_kinds() ->
    beamtalk_workspace_kinds:all().

-doc """
The side (`instance` | `class`) a method-shaped entry targets, or `undefined`
for an entry with no side (`'new-class'`, `unknown`) (ADR 0112).

The supported way to read side — never pattern-match `#entry.side` or
`entry_kind/1` directly for this. A `'remove-method'` entry stores `side`
explicitly (`kind` alone can no longer double as the side discriminator once
it is spent distinguishing removal from patch); a legacy `instance`/`class`
-kind patch entry has no stored `side` — it derives one from its own `kind`,
exactly as `kind` always doubled for side before this ADR. This single
accessor is what both the shared shadow key (`shadow_key/1`, used by flush) and `revert:`'s side-resolution
(`beamtalk_workspace_revert:revert_side/1`) key/resolve on,
per ADR 0112's required fix to ADR 0082's `(class, selector)`-only shadow key.
""".
-spec entry_side(entry()) -> side() | undefined.
entry_side(#entry{side = Side}) when Side =/= undefined -> Side;
entry_side(#entry{kind = instance}) -> instance;
entry_side(#entry{kind = class}) -> class;
entry_side(#entry{}) -> undefined.

-spec entry_intent(entry()) -> intent().
entry_intent(#entry{intent = V}) -> V.

-doc """
What an entry changed, for a message: `Class>>selector`, the class, or the path of a file in
the project.
""".
-spec entry_name(entry()) -> binary().
entry_name(#entry{kind = file, source_file = File}) ->
    beamtalk_repl_paths:in_project(File);
entry_name(#entry{class = Class, selector = undefined}) ->
    Class;
entry_name(#entry{class = Class, selector = Selector}) ->
    <<Class/binary, ">>", Selector/binary>>.

-spec entry_flushable(entry()) -> boolean().
entry_flushable(#entry{flushable = V}) -> V.

-spec entry_not_flushable_reason(entry()) -> binary() | undefined.
entry_not_flushable_reason(#entry{not_flushable_reason = V}) -> V.

-spec entry_author(entry()) -> binary().
entry_author(#entry{author = V}) -> V.

-spec entry_author_kind(entry()) -> author_kind().
entry_author_kind(#entry{author_kind = V}) -> V.

-ifdef(TEST).
-spec entry_is_orphan(entry()) -> boolean().
entry_is_orphan(#entry{orphan = V}) -> V.
-endif.

-spec entry_is_prior_epoch(entry()) -> boolean().
entry_is_prior_epoch(#entry{prior_epoch = V}) -> V.

-doc "Whether an entry was undone or dropped, so that nothing of it is live or on disk.".
-spec entry_cancelled(entry()) -> boolean().
entry_cancelled(#entry{cancelled = V}) -> V.

-doc "The number the next entry was to get when this one was undone or dropped.".
-spec entry_cancelled_at(entry()) -> non_neg_integer() | undefined.
entry_cancelled_at(#entry{cancelled_at = V}) -> V.

-doc "The mark that the edit of an entry was made with, for `with_save_mark/2` to make it again.".
-spec entry_save_mark(entry()) -> beamtalk_refactor_support:save_mark().
entry_save_mark(#entry{without_save = true, turn = Turn}) -> {no_save, Turn};
entry_save_mark(#entry{}) -> may_save.

-doc """
Whether `Entry` changed the running code since the entry numbered `Seq` was made:
it was made after that and stands, or it was made before and undone after. What was
both made and undone since then changed nothing.
""".
-spec changed_code_since(entry(), non_neg_integer()) -> boolean().
changed_code_since(#entry{seq = Made, cancelled = Cancelled}, Seq) when Made > Seq ->
    not Cancelled;
changed_code_since(#entry{seq = Made, cancelled_at = Undone}, Seq) when is_integer(Undone) ->
    Made < Seq andalso Undone > Seq;
changed_code_since(_Entry, _Seq) ->
    false.

-spec entry_flushed(entry()) -> boolean().
entry_flushed(#entry{flushed = V}) -> V.

-spec entry_source_file(entry()) -> binary() | undefined.
entry_source_file(#entry{source_file = V}) -> V.

%% The file the class had before a `'class-def'` entry's whole new text replaced it.
-spec entry_undo_source_file(entry()) -> binary() | undefined.
entry_undo_source_file(#entry{undo_source_file = V}) -> V.

-doc """
The seq of the pending method rename this edit was made after, or `undefined`
(BT-6910).
""".
-spec entry_after_rename(entry()) -> non_neg_integer() | undefined.
entry_after_rename(#entry{after_rename = V}) -> V.

-spec entry_span(entry()) -> span() | undefined.
entry_span(#entry{span = V}) -> V.

-ifdef(TEST).
-spec entry_source_ref(entry()) -> binary() | undefined.
entry_source_ref(#entry{source_ref = V}) -> V.
-endif.

-ifdef(TEST).
-spec entry_prev_source_ref(entry()) -> binary() | undefined.
entry_prev_source_ref(#entry{prev_source_ref = V}) -> V.
-endif.

-doc "The pre-rename class name for a `'rename-class'` entry (ADR 0114); `undefined` otherwise.".
-spec entry_old_class(entry()) -> binary() | undefined.
entry_old_class(#entry{old_class = V}) -> V.

-doc "The pre-rename selector for a `'rename-method'` entry (ADR 0114); `undefined` otherwise.".
-spec entry_old_selector(entry()) -> binary() | undefined.
entry_old_selector(#entry{old_selector = V}) -> V.

-doc "The pre-rename file path for a `'rename-class'` entry (ADR 0114); `undefined` otherwise.".
-spec entry_old_path(entry()) -> binary() | undefined.
entry_old_path(#entry{old_path = V}) -> V.

-doc "The post-rename file path for a `'rename-class'` entry (ADR 0114); `undefined` otherwise.".
-spec entry_new_path(entry()) -> binary() | undefined.
entry_new_path(#entry{new_path = V}) -> V.

-doc """
The multi-site rewrite list for a `'rename-class'`/`'rename-method'` entry
(ADR 0114); `undefined` otherwise. `sites[0]` is always the
definition/declaration site; a bare `undefined` element (rather than a
`site()` map) is the dynamic-class "no declaration site" case.
""".
-spec entry_sites(entry()) -> [site() | undefined] | undefined.
entry_sites(#entry{sites = V}) -> V.

-doc "The sites of a rename that a flush still has to write (see `mark_flushed/2`).".
-spec entry_open_sites(entry()) -> [site()].
entry_open_sites(#entry{sites = undefined}) ->
    [];
entry_open_sites(#entry{sites = Sites}) ->
    [S || S <- Sites, S =/= undefined, not is_map_key(written, S)].

-ifdef(TEST).
-doc """
The reported-but-never-rewritten candidate sender list for a
`'rename-method'` entry (ADR 0114); `undefined` otherwise
(including for `'rename-class'`, which has no candidate tier).
""".
-spec entry_candidate_sites(entry()) -> [candidate_site()] | undefined.
entry_candidate_sites(#entry{candidate_sites = V}) -> V.
-endif.

-doc """
Read the patched method body (or full new-class source) recorded for `Entry`
from `<workspace>/changes/sources/<source_ref>.bt`.

Returns `{ok, Body}` or `{error, Reason}`. Used by `Workspace flush` (ADR 0082
Phase 2) to splice the patched body back into the on-disk file. In run mode (no
workspace_id, no `changes/` dir) returns `{error, no_workspace}`. A
`'remove-method'` entry (ADR 0112) has no `source_ref` — there is no new body,
the operation only deletes text — so this returns `{error, no_source}` rather
than crashing on the missing filename.
""".
-spec read_source_body(entry()) -> {ok, binary()} | {error, term()}.
read_source_body(#entry{source_ref = undefined}) ->
    {error, no_source};
read_source_body(#entry{source_ref = Ref}) ->
    read_source_file(Ref).

-doc """
Read the recorded prior on-disk body for `Entry` from
`<workspace>/changes/sources/<prev_source_ref>.bt`.

Returns `{ok, Body}` or `{error, Reason}`. New-class entries (no
`prev_source_ref`) return `{error, no_prev_source}`. Used by `Workspace flush`
to detect external edits before splicing.
""".
-spec read_prev_source_body(entry()) -> {ok, binary()} | {error, term()}.
read_prev_source_body(#entry{prev_source_ref = undefined}) ->
    {error, no_prev_source};
read_prev_source_body(#entry{prev_source_ref = Ref}) ->
    read_source_file(Ref).

-spec read_source_file(binary()) -> {ok, binary()} | {error, term()}.
read_source_file(Ref) ->
    maybe
        {ok, Path} ?= source_file_path(Ref),
        file:read_file(Path)
    end.

-doc "The file `read_source_body/1` reads, for a message to the user.".
-spec source_body_path(entry()) -> {ok, file:filename()} | {error, term()}.
source_body_path(#entry{source_ref = undefined}) ->
    {error, no_source};
source_body_path(#entry{source_ref = Ref}) ->
    source_file_path(Ref).

-spec source_file_path(binary()) -> {ok, file:filename()} | {error, term()}.
source_file_path(Ref) ->
    case gen_server:call(?MODULE, get_sources_dir) of
        {ok, SourcesDir} -> {ok, filename:join(SourcesDir, binary_to_list(Ref))};
        undefined -> {error, no_workspace}
    end.

-doc """
Read the whole class source a `'class-def'` entry's redefinition replaced, and
the module and file the class had then (`undefined` for a class without a file).
`{error, _}` for every other kind, and for an entry of an older build.
""".
-spec read_undo_source(entry()) ->
    {ok, binary(), {binary() | undefined, binary() | undefined}} | {error, term()}.
read_undo_source(#entry{undo_source_ref = Ref, undo_source_file = File, undo_module = Module}) ->
    case read_site_body(Ref) of
        {ok, Body} -> {ok, Body, {Module, File}};
        {error, _} = Error -> Error
    end.

-doc """
Read one rewrite site's own recorded body (its `source_ref` or
`prev_source_ref`) from `<workspace>/changes/sources/<ref>.bt` (ADR 0114).

Generalizes `read_source_body/1`/`read_prev_source_body/1` to a `site()`'s
own per-site ref, rather than the OWNING ENTRY's top-level `source_ref`/
`prev_source_ref` — which are always `undefined` for a `'rename-class'`/
`'rename-method'` entry (the per-site bodies live under `sites` instead, see
the ChangeEntry schema doc's `source_ref`/`sites` rows). `beamtalk_workspace_
flush`'s multi-site rename-class splice needs to read a specific site's ref
directly, so this takes the raw `binary() | undefined` ref rather than an
`entry()` — reuses `read_source_file/1` verbatim (AGENTS.md's no-duplicate-
implementations rule) rather than re-deriving the `sources/` path lookup.

Returns `{error, no_source}` for `undefined` — mirroring `read_source_body/1`'s
handling of an absent top-level `source_ref` — rather than crashing on a
missing filename: a site legitimately has an `undefined` `source_ref` or
`prev_source_ref` (e.g. a site discovered but never itself given a body ref).
""".
-spec read_site_body(binary() | undefined) -> {ok, binary()} | {error, term()}.
read_site_body(undefined) ->
    {error, no_source};
read_site_body(Ref) when is_binary(Ref) ->
    read_source_file(Ref).

-doc """
Persist one rewrite site's body to the ChangeLog's `sources/` directory and
return its ref filename, for building a `'rename-class'`/`'rename-method'`
entry's `sites` list (ADR 0114).

Generalizes the single-body persistence `do_append/2` already performs for a
whole entry's `source`/`prev_source` (`write_optional_source/3`) to the
N-body case a multi-site rewrite needs — one call per site per body (a site
typically has both a `source` and a `prev_source` body). Callers write every
site's bodies via this function BEFORE calling `append/1`: a `site()`'s
`source_ref`/`prev_source_ref` fields are already-persisted refs by the time
`append/1`'s `append_input()` map is built, unlike the top-level `source`/
`prev_source` keys, which name raw bodies `do_append/2` persists itself
against the entry's own `seq` — not yet assigned at the point a caller is
still assembling a multi-site `sites` list.

Returns `undefined` for `undefined` (nothing to write — mirrors
`write_optional_source/3`'s no-op for an absent body) and in run mode (no
workspace; nothing durable to persist a ref against, and every reader of a
`site()`'s refs already tolerates an absent one). Returns `{error, Reason}`
on a write failure — callers should log and drop to `undefined` rather than
fail the whole rewrite, mirroring how a ChangeLog write failure elsewhere is
already best-effort from its caller's point of view.
""".
-spec store_site_body(binary() | undefined) -> {ok, binary()} | undefined | {error, term()}.
store_site_body(undefined) ->
    undefined;
store_site_body(Body) when is_binary(Body) ->
    case gen_server:call(?MODULE, get_sources_dir) of
        undefined ->
            undefined;
        {ok, SourcesDir} ->
            Ref = site_body_ref_filename(),
            Path = filename:join(SourcesDir, binary_to_list(Ref)),
            case beamtalk_workspace_changelog_log:write_file_atomic(Path, Body) of
                ok -> {ok, Ref};
                {error, _} = Err -> Err
            end
    end.

%% sources/site-<unique>.bt — a rewrite site's body ref filename. Unlike
%% `source_ref_filename/2` (keyed by the owning entry's own `seq`, assigned
%% only once `do_append/2` runs), a site's body must be written BEFORE the
%% entry's `seq` is known (see `store_site_body/1`'s doc) — `erlang:unique_
%% integer/1` gives a monotonic, collision-free name with no such ordering
%% dependency.
-spec site_body_ref_filename() -> binary().
site_body_ref_filename() ->
    Unique = erlang:unique_integer([positive, monotonic]),
    iolist_to_binary([<<"site-">>, integer_to_binary(Unique), <<".bt">>]).

%%% ----------------------------------------------------------------------------
%%% gen_server callbacks
%%% ----------------------------------------------------------------------------

init(Config) ->
    %% Inherit the runtime logging domain for every log call from this process.
    beamtalk_logging_config:set_domain(runtime),
    WorkspaceId = maps:get(workspace_id, Config, undefined),
    ChangesDir = beamtalk_workspace_changelog_log:changes_dir(WorkspaceId),
    beamtalk_workspace_changelog_log:warn_if_persistence_skipped(WorkspaceId, ChangesDir),
    ensure_ets(),
    State0 = #state{
        changes_dir = ChangesDir,
        log_path = beamtalk_workspace_changelog_log:log_path(ChangesDir),
        next_seq = 0,
        epoch = 0
    },
    beamtalk_workspace_changelog_log:sweep_stale_temps(ChangesDir),
    State1 = beamtalk_workspace_changelog_log:load_from_disk(State0),
    %% A persisted log may already exceed MAX_ENTRIES (it was written by an older
    %% build, hand-edited, or restored from backup). The ring bound is otherwise
    %% only enforced on append, so trim the overflow now rather than letting a
    %% large log linger until the next mutation.
    State = maybe_rotate(State1),
    {ok, State}.

handle_call({append, Input}, _From, State) ->
    case do_append(Input, State) of
        {ok, Seq, State1} ->
            {reply, {ok, Seq}, State1};
        {error, _Reason} = Err ->
            {reply, Err, State}
    end;
handle_call({retire_new_class_or_append, ClassNameBin, Input}, _From, State) ->
    retire_or_append(pending_new_class_seqs(ClassNameBin), Input, State);
handle_call({retire_added_method_or_append, Input}, _From, State) ->
    #{class := Class, selector := Selector, side := Side} = Input,
    Target = method_shadow_key(Class, Selector, Side, maps:get(after_rename, Input, undefined)),
    Seqs =
        case Input of
            %% Only the removal from a class without a file says so.
            #{prev_absent := true} -> pending_seqs_since_defined(Target);
            _ -> pending_target_seqs(Target)
        end,
    retire_or_append(Seqs, Input, State);
handle_call(epoch, _From, State) ->
    {reply, State#state.epoch, State};
handle_call({mark_flushed, Seqs, Written, Moved}, _From, State) ->
    Reply = do_mark_flushed(Seqs, Written, Moved, false, State),
    {reply, Reply, State#state{rotation_stuck = false}};
handle_call({retire_entries, Seqs}, _From, State) ->
    Reply = do_mark_flushed(Seqs, #{}, #{}, true, State),
    {reply, Reply, State#state{rotation_stuck = false}};
handle_call(get_sources_dir, _From, State) ->
    case State#state.changes_dir of
        undefined ->
            {reply, undefined, State};
        Dir ->
            {reply, {ok, filename:join(Dir, "sources")}, State}
    end;
handle_call(clear, _From, State) ->
    ets:delete_all_objects(?ETS_TABLE),
    beamtalk_workspace_changelog_log:truncate_log(State),
    ok = announce_changed(),
    {reply, ok, State#state{rotation_stuck = false}};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%% ----------------------------------------------------------------------------
%%% Append
%%% ----------------------------------------------------------------------------

-spec do_append(append_input(), #state{}) ->
    {ok, non_neg_integer(), #state{}} | {error, #beamtalk_error{}}.
do_append(RawInput, State) ->
    %% BT-4173: entries persist raw bytes (disk format stability) — unwrap
    %% tagged Strings from FFI input at the boundary.
    Input = normalize_append_input(RawInput),
    Seq = State#state.next_seq,
    Source = maps:get(source, Input, undefined),
    %% ADR 0112: `source` is optional — a `'remove-method'` entry has no new
    %% body, so it gets no `source_ref` (and therefore no on-disk source file;
    %% mirrors how `prev_source_ref` already stays `undefined` when there is
    %% no `prev_source`).
    SourceRef =
        case Source of
            undefined -> undefined;
            _ -> beamtalk_workspace_changelog_log:source_ref_filename(Seq, source)
        end,
    PrevSource = maps:get(prev_source, Input, undefined),
    PrevSourceRef =
        case PrevSource of
            undefined -> undefined;
            _ -> beamtalk_workspace_changelog_log:source_ref_filename(Seq, prev)
        end,
    Entry = #entry{
        seq = Seq,
        ts = erlang:system_time(millisecond),
        epoch = State#state.epoch,
        class = maps:get(class, Input),
        selector = maps:get(selector, Input, undefined),
        kind = maps:get(kind, Input),
        side = maps:get(side, Input, undefined),
        source_ref = SourceRef,
        prev_source_ref = PrevSourceRef,
        prev_absent = maps:get(prev_absent, Input, undefined),
        without_save = maps:get(without_save, Input, undefined),
        turn = maps:get(turn, Input, undefined),
        undo_source_ref = maps:get(undo_source_ref, Input, undefined),
        undo_source_file = maps:get(undo_source_file, Input, undefined),
        undo_module = maps:get(undo_module, Input, undefined),
        source_file = maps:get(source_file, Input, undefined),
        span = maps:get(span, Input, undefined),
        old_class = maps:get(old_class, Input, undefined),
        old_selector = maps:get(old_selector, Input, undefined),
        old_path = maps:get(old_path, Input, undefined),
        new_path = maps:get(new_path, Input, undefined),
        sites = maps:get(sites, Input, undefined),
        candidate_sites = maps:get(candidate_sites, Input, undefined),
        intent = maps:get(intent, Input),
        flushable = maps:get(flushable, Input),
        not_flushable_reason = maps:get(not_flushable_reason, Input, undefined),
        author = maps:get(author, Input),
        author_kind = maps:get(author_kind, Input),
        after_rename = maps:get(after_rename, Input, undefined)
    },
    case beamtalk_workspace_changelog_log:persist_append(Entry, Source, PrevSource, State) of
        ok ->
            ets:insert(?ETS_TABLE, {Seq, Entry}),
            State1 = State#state{next_seq = Seq + 1},
            State2 = maybe_rotate(State1),
            ok = announce_changed(),
            {ok, Seq, State2};
        {error, Reason} ->
            {error, append_error(Reason)}
    end.

%% BT-4173: unwrap tagged-String text fields from FFI `append:` input —
%% the entry record and on-disk format stay raw binaries.
-spec normalize_append_input(map()) -> map().
normalize_append_input(Input) ->
    Fields = [
        class,
        selector,
        source,
        prev_source,
        source_file,
        old_class,
        old_selector,
        old_path,
        new_path,
        author,
        not_flushable_reason
    ],
    lists:foldl(
        fun(Field, Acc) ->
            case maps:get(Field, Acc, undefined) of
                {beamtalk_string, Bin} when is_binary(Bin) -> Acc#{Field => Bin};
                _ -> Acc
            end
        end,
        Input,
        Fields
    ).

%% Reply for a removal of something that may never have been on disk: retire its
%% pending entries, or, with none to retire or if that fails, append `Input`.
-spec retire_or_append([non_neg_integer()], append_input(), #state{}) ->
    {reply, {ok, cancelled | {appended, non_neg_integer()}} | {error, term()}, #state{}}.
retire_or_append([], Input, State) ->
    append_removal(Input, State);
retire_or_append(Seqs, Input, State) ->
    case do_mark_flushed(Seqs, #{}, #{}, true, State) of
        ok ->
            {reply, {ok, cancelled}, State#state{rotation_stuck = false}};
        {error, Reason} ->
            ?LOG_ERROR(
                "Failed to retire the pending entries of a removed class or method",
                #{
                    class => maps:get(class, Input),
                    reason => Reason,
                    domain => [beamtalk, runtime]
                }
            ),
            append_removal(Input, State)
    end.

-spec append_removal(append_input(), #state{}) ->
    {reply, {ok, {appended, non_neg_integer()}} | {error, term()}, #state{}}.
append_removal(Input, State) ->
    case do_append(Input, State) of
        {ok, Seq, State1} ->
            {reply, {ok, {appended, Seq}}, State1};
        {error, _Reason} = Err ->
            {reply, Err, State}
    end.

%% The seqs of a class's active entries that a removal retires: the pending
%% `'new-class'` and what came after it (`'class-def'`, method patches), none
%% without one. Entries from before it are of an earlier class of that name, such as
%% its pending removal, and stay. The class may have been renamed since it was created
%% (BT-7156). Its renames are no edits of the class alone: `gone_with/3` takes out of
%% them what they changed in its file.
-spec pending_new_class_seqs(binary()) -> [non_neg_integer()].
pending_new_class_seqs(ClassNameBin) ->
    All = entries(),
    Pending = [
        E
     || E <- All,
        is_active(E),
        not lists:member(E#entry.kind, ['rename-class', 'rename-method']),
        name_until(infinity, E, All) =:= ClassNameBin
    ],
    case [E#entry.seq || E <- Pending, E#entry.kind =:= 'new-class'] of
        [] -> [];
        Created -> [E#entry.seq || E <- Pending, E#entry.seq >= lists:max(Created)]
    end.

%% Mark each given seq's entry as flushed. Updates ETS in-place and rewrites the
%% on-disk log so the flag survives restart. Unknown seqs are silently skipped
%% (idempotent: callers can pass the full pending set without checking each
%% entry first). The whole-log rewrite is atomic via temp+rename so a crash
%% mid-update never truncates the log; a crash *before* the rewrite leaves the
%% in-memory ETS still showing entries as flushed while disk does not. To avoid
%% diverging the live view from disk, we only flip the ETS flag *after* the
%% log rewrite returns ok.
-spec do_mark_flushed(
    [non_neg_integer()], #{non_neg_integer() => [binary()]}, moved_files(), boolean(), #state{}
) -> ok | {error, term()}.
do_mark_flushed(Seqs, Written, Moved, Cancelled, State) ->
    SeqSet = sets:from_list(Seqs, [{version, 2}]),
    All = entries(),
    Marked = [E || E <- All, sets:is_element(E#entry.seq, SeqSet)],
    Gone =
        case Cancelled of
            false -> [E || #entry{kind = 'remove-class'} = E <- Marked];
            true -> [E || #entry{kind = 'new-class'} = E <- Marked]
        end,
    Retire = fun(E) ->
        E#entry{flushed = true, cancelled = true, cancelled_at = State#state.next_seq}
    end,
    Updated = lists:map(
        fun(E) ->
            case sets:is_element(E#entry.seq, SeqSet) of
                true when Cancelled, not E#entry.cancelled ->
                    Retire(E);
                true ->
                    E#entry{flushed = true};
                false ->
                    Open = after_moves(
                        written_sites(E, maps:get(E#entry.seq, Written, [])), Moved
                    ),
                    case is_active(E) andalso gone_with(Open, Gone, All) of
                        false -> Open;
                        %% What a flush wrote of it stays known as written.
                        written -> Open#entry{flushed = true};
                        true -> Retire(E);
                        #entry{} = Rest -> Rest
                    end
            end
        end,
        All
    ),
    case beamtalk_workspace_changelog_log:rewrite_log(Updated, State) of
        ok ->
            lists:foreach(fun(E) -> ets:insert(?ETS_TABLE, {E#entry.seq, E}) end, Updated),
            announce_changed();
        {error, _} = Err ->
            Err
    end.

%% Whether an unsaved edit went with one of the classes in `Gone`: a class whose removal is
%% written now, or a new one that is taken back, which `Gone` has the creation of. Its file
%% is deleted, or is never written. A rename may have changed other files too: the answer is
%% then the entry with what is left to write, or `written' when it is written to all of them.
-spec gone_with(entry(), [entry()], [entry()]) -> boolean() | written | entry().
gone_with(#entry{seq = Seq, kind = Kind} = Entry, Gone, All) ->
    During = [G || G <- Gone, is_in_life(Seq, G)],
    case beamtalk_workspace_kinds:rename(Kind) of
        none ->
            lists:any(
                fun
                    (#entry{kind = 'remove-class', class = Class, seq = RemovedAt}) ->
                        name_until(RemovedAt, Entry, All) =:= Class;
                    (#entry{kind = 'new-class'}) ->
                        %% Whoever takes the creation back names the edits that go with it.
                        false
                end,
                During
            );
        _Rename ->
            Files = [F || #entry{source_file = <<_/binary>> = F} <- During],
            case without_sites_in(Entry, Files) of
                Entry ->
                    false;
                #entry{sites = Sites} = Rest ->
                    case {entry_open_sites(Rest), lists:any(fun is_map/1, Sites)} of
                        {[_ | _], _} -> Rest;
                        {[], true} -> written;
                        {[], false} -> true
                    end
            end
    end.

%% Whether entry `Seq` can be about a class that was there until, or from, the given entry.
-spec is_in_life(non_neg_integer(), entry()) -> boolean().
is_in_life(Seq, #entry{kind = 'remove-class', seq = RemovedAt}) -> Seq < RemovedAt;
is_in_life(Seq, #entry{kind = 'new-class', seq = CreatedAt}) -> Seq > CreatedAt.

%% The name that the class of an entry had at `Until`, after the renames made since, or its
%% last one if it was removed. Followed from the entry on: a later class can have a name
%% that this one had before.
-spec name_until(non_neg_integer() | infinity, entry(), [entry()]) -> binary().
name_until(_Until, #entry{class = Class, kind = 'remove-class'}, _All) ->
    Class;
name_until(Until, #entry{class = Class, seq = Seq}, All) ->
    {Name, _} = follow_name(Class, name_events(Seq, Until, All)),
    Name.

%% The last name of the class that is called `Name` before `Events`, and the removal of the
%% class, if there is one.
-spec follow_name(binary(), [entry()]) -> {binary(), entry() | undefined}.
follow_name(Name, Events) ->
    case lists:dropwhile(fun(E) -> name_lost(E) =/= Name end, Events) of
        [#entry{kind = 'rename-class', class = New} | Later] -> follow_name(New, Later);
        [Removal | _] -> {Name, Removal};
        [] -> {Name, undefined}
    end.

%% A rename without its sites in `Files', which are deleted. Without the definition, it is as
%% that of a class that has no declaration in a file, and moves none.
-spec without_sites_in(entry(), [binary()]) -> entry().
without_sites_in(#entry{sites = [Definition | Others]} = Entry, Files) ->
    IsGone = fun
        (#{source_file := F}) -> lists:member(F, Files);
        (undefined) -> false
    end,
    Kept = [S || S <- Others, not IsGone(S)],
    case IsGone(Definition) of
        true -> Entry#entry{sites = [undefined | Kept], old_path = undefined, new_path = undefined};
        false -> Entry#entry{sites = [Definition | Kept]}
    end;
without_sites_in(Entry, _Files) ->
    Entry.

-spec written_sites(entry(), [binary()]) -> entry().
written_sites(Entry, []) ->
    Entry;
written_sites(#entry{sites = Sites} = Entry, Files) ->
    Entry#entry{
        sites = [
            case S of
                #{source_file := F} ->
                    case lists:member(F, Files) of
                        true -> S#{written => true};
                        false -> S
                    end;
                undefined ->
                    undefined
            end
         || S <- Sites
        ]
    }.

%% A pending entry with the present path of each file that an earlier rename has moved.
-spec after_moves(entry(), moved_files()) -> entry().
after_moves(#entry{flushed = false, seq = Seq} = Entry, Moved) ->
    Paths = maps:from_list([Move || Mover := Move <- Moved, Mover < Seq]),
    Now = fun(Path) -> maps:get(Path, Paths, Path) end,
    Entry#entry{
        source_file = Now(Entry#entry.source_file),
        old_path = Now(Entry#entry.old_path),
        undo_source_file = Now(Entry#entry.undo_source_file),
        sites =
            case Entry#entry.sites of
                undefined ->
                    undefined;
                Sites ->
                    [
                        case S of
                            #{source_file := F} -> S#{source_file := Now(F)};
                            undefined -> undefined
                        end
                     || S <- Sites
                    ]
            end
    };
after_moves(Entry, _Moved) ->
    Entry.

%% Tell whoever shows the ChangeLog that it changed, once a reader can see the change (BT-6951).
%% The `ClassLoaded` of the same edit is no such sign: it comes before the entry is written.
-spec announce_changed() -> ok.
announce_changed() ->
    beamtalk_announcements:system_announce_safe('ChangeLogChanged', #{}).

%%% ----------------------------------------------------------------------------
%%% Bounded ring + archive rotation
%%% ----------------------------------------------------------------------------

%% When the on-disk log exceeds MAX_ENTRIES, archive the oldest *inactive*
%% entries (flushed, orphaned or prior-epoch; see `is_active/1`) as a segment
%% (metadata as a gzipped .jsonl, the referenced source bodies as a gzipped tar)
%% and drop them from the live log + ETS. Human and agent entries are pruned on
%% equal footing.
%%
%% Active entries are the unflushed live edits that `flush`, `changes` and
%% `revert:` operate on; archiving one would silently lose it (BT-5016), so they
%% are never rotated out. If the active entries alone exceed the bound, the ring
%% is left over its limit (nothing is dropped) and one WARNING is logged until
%% the overflow clears (flush or `changes clear`).
%%
%% Rotation is transactional: the live ETS and changes.jsonl are mutated ONLY
%% after the archive segment is written AND the trimmed log is rewritten, both
%% successfully. If archiving or the rewrite fails (disk full, permissions,
%% tar/gzip error) the existing ETS + log are left untouched and the error is
%% logged — a failed rotation must never lose history or leave disk inconsistent.
-spec maybe_rotate(#state{}) -> #state{}.
maybe_rotate(#state{changes_dir = undefined} = State) ->
    State;
maybe_rotate(#state{rotation_stuck = true} = State) ->
    %% Nothing was archivable last time and only a flush / clear can change that
    %% (BT-5084): do not rescan the whole table on every append.
    State;
maybe_rotate(State) ->
    All = entries(),
    Overflow = length(All) - ?MAX_ENTRIES,
    case Overflow > 0 of
        false ->
            State#state{ring_overflow_warned = false};
        true ->
            Archivable = [E || E <- All, not is_active(E)],
            ToArchive = lists:sublist(Archivable, Overflow),
            State1 =
                case ToArchive of
                    [] ->
                        State;
                    _ ->
                        ArchSeqs = sets:from_list([E#entry.seq || E <- ToArchive], [{version, 2}]),
                        ToKeep = [E || E <- All, not sets:is_element(E#entry.seq, ArchSeqs)],
                        beamtalk_workspace_changelog_log:rotate_transactional(
                            ToArchive, ToKeep, State
                        )
                end,
            %% Only a scan that finds nothing to archive proves the ring is stuck; a
            %% failed rotation (I/O error) must be retried by the next append.
            Stuck = ToArchive =:= [],
            warn_active_overflow(Overflow - length(ToArchive), State1#state{rotation_stuck = Stuck})
    end.

%% Warn once per overflow episode that unflushed entries alone exceed the bound.
-spec warn_active_overflow(integer(), #state{}) -> #state{}.
warn_active_overflow(Unarchivable, #state{ring_overflow_warned = false} = State) when
    Unarchivable > 0
->
    ?LOG_WARNING(
        "ChangeLog holds more than the ring bound of unflushed entries; "
        "none are archived. Run `Workspace flush` or `Workspace changes clear`.",
        #{
            max_entries => ?MAX_ENTRIES,
            unarchivable => Unarchivable,
            domain => [beamtalk, runtime]
        }
    ),
    State#state{ring_overflow_warned = true};
warn_active_overflow(Unarchivable, State) when Unarchivable =< 0 ->
    State#state{ring_overflow_warned = false};
warn_active_overflow(_Unarchivable, State) ->
    State.

-spec ensure_ets() -> ok.
ensure_ets() ->
    case ets:whereis(?ETS_TABLE) of
        undefined ->
            ets:new(?ETS_TABLE, [named_table, public, ordered_set, {read_concurrency, true}]);
        _ ->
            ets:delete_all_objects(?ETS_TABLE)
    end,
    ok.

%%% ----------------------------------------------------------------------------
%%% Errors
%%% ----------------------------------------------------------------------------

-spec append_error(term()) -> #beamtalk_error{}.
append_error(Reason) ->
    #beamtalk_error{
        kind = changelog_write_error,
        class = 'ChangeLog',
        selector = 'append:',
        %% BT-4173: error message/hint are tagged Strings (see beamtalk.hrl).
        message = beamtalk_primitive:string_from_binary(
            <<"Failed to persist ChangeLog entry to disk">>
        ),
        hint = beamtalk_primitive:string_from_binary(
            <<"Check that the workspace changes/ directory is writable">>
        ),
        details = #{reason => Reason}
    }.
