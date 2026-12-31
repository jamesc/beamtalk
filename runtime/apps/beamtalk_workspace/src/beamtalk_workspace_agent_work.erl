%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_agent_work).

%%% **DDD Context:** Workspace Context

-moduledoc """
What on disk and in Git is a hosted agent's own work (ADR 0169 Amendment 6): what its saves
wrote into which file, and which commits it made. A commit or a push of anything else is the
case `others_changes`, about which the person is asked.

**Files.** Each save that wrote changes of an agent, and nothing else, into a file is noted (`before_write/3`,
`after_write/1`): the file before and after, and the question that each change in it was made for.
`questions_of/3`
then says whose work a file is, compared with the last commit: those questions, if every save
since that commit found the file just as the commit or the save before had left it, and if the
file is now as the last one left it. In any other case it says `unknown`. An edit from outside, whenever
it was made, breaks this chain, and nobody has to notice it.

**Commits.** `committed/2` notes one that is just what was allowed.

Everything here is gone after a restart of the workspace, and then nothing counts as the agent's.
It is a note for the question to the person and no protection: code that an agent evaluates can call
these functions.
""".

-behaviour(gen_server).

-export([start_link/0, before_write/3, after_write/1, content_of/1, questions_of/3]).
-export([committed/2, question_of_commit/1]).
-export([init/1, handle_call/3, handle_cast/2]).

-export_type([content/0, work/0]).

%% A digest of what a file has, or that there is no such file.
-type content() :: binary() | absent | {unreadable, atom()}.
-type question() :: beamtalk_workspace_turns:turn().
%% What one save of an agent's changes alone did to the file `path` of the project.
-type step() :: #{
    path := binary(),
    before := content(),
    'after' := content(),
    questions := [question()]
}.
-type work() :: [step()].
%% The newest step first, each of which begins where the one before ended.
-type state() :: #{
    files := #{binary() => [step()]}, commits := #{binary() => question()}
}.

%% Of a file that is saved more often without a commit, the oldest are forgotten.
-define(MAX_STEPS, 200).

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
What a save of `Entries` is about to do to these files, each with the place where its text is now and
the one where the text that it gets waits, if it gets one. So an edit by somebody else right after the
save isn't taken for a part of it.
`Older` answers those that these were made on top of. A save with anything of somebody else needs no
note: it breaks the chain by itself.
""".
-spec before_write(
    [{binary(), file:filename_all(), file:filename_all() | none}],
    [beamtalk_workspace_changelog:entry()],
    fun(() -> [beamtalk_workspace_changelog:entry()])
) -> work().
before_write(Places, Entries, Older) ->
    maybe
        {ok, [_ | _] = Questions} ?= only_agents(Entries),
        {ok, More} ?= only_agents(Older()),
        [
            #{
                path => beamtalk_repl_paths:in_project(File),
                before => on_disk(Now),
                'after' => then(Next),
                questions => lists:usort(Questions ++ More)
            }
         || {File, Now, Next} <- Places
        ]
    else
        _ -> []
    end.

-spec only_agents([beamtalk_workspace_changelog:entry()]) -> {ok, [question()]} | no.
only_agents(Entries) ->
    Questions = [beamtalk_workspace_changelog:entry_save_mark(E) || E <- Entries],
    case lists:member(may_save, Questions) of
        true -> no;
        false -> {ok, [Question || {no_save, Question} <- Questions]}
    end.

-spec then(file:filename_all() | none) -> content().
then(none) -> absent;
then(Place) -> on_disk(Place).

-doc "The save has done it.".
-spec after_write(work()) -> ok.
after_write([]) ->
    ok;
after_write(Work) ->
    call({saved, Work}, ok).

%% A text that can't be read is no text that something else can have.
-spec on_disk(file:filename_all()) -> content().
on_disk(Place) ->
    case file:read_file(Place) of
        {ok, Bytes} -> content_of(Bytes);
        {error, enoent} -> absent;
        {error, Reason} -> {unreadable, Reason}
    end.

-doc "What a file with these bytes is compared by.".
-spec content_of(binary()) -> content().
content_of(Bytes) -> crypto:hash(sha256, Bytes).

-doc """
The questions for which an agent made everything by which the file `Path` of the project differs from
`Committed`, or `unknown` if somebody else changed it, too, or it can't be told. `Now` is what the
file has.
""".
-spec questions_of(binary(), content(), content()) -> [question()] | unknown.
questions_of(Path, Committed, Now) ->
    call({questions_of, Path, Committed, Now}, unknown).

-doc "An agent made the commit `Id` for this question, and it is what was allowed.".
-spec committed(binary(), question()) -> ok.
committed(Id, Question) ->
    call({committed, Id, Question}, ok).

-doc "The question that the commit `Id` was made for, or `unknown`.".
-spec question_of_commit(binary()) -> question() | unknown.
question_of_commit(Id) ->
    call({question_of_commit, Id}, unknown).

%% Without the server nothing is known, and a save or a commit goes on all the same.
-spec call(term(), Else) -> term() | Else.
call(Request, Else) ->
    try
        gen_server:call(?MODULE, Request)
    catch
        exit:_ -> Else
    end.

-spec init([]) -> {ok, state()}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, #{files => #{}, commits => #{}}}.

handle_call({saved, Steps}, _From, #{files := Files} = State) ->
    {reply, ok, State#{files := lists:foldl(fun add/2, Files, Steps)}};
handle_call({questions_of, Path, Committed, Now}, _From, #{files := Files} = State) ->
    {reply, questions(maps:get(Path, Files, []), Committed, Now), State};
handle_call({committed, Id, Question}, _From, #{commits := Commits} = State) ->
    {reply, ok, State#{commits := Commits#{Id => Question}}};
handle_call({question_of_commit, Id}, _From, #{commits := Commits} = State) ->
    {reply, maps:get(Id, Commits, unknown), State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

-spec add(step(), #{binary() => [step()]}) -> #{binary() => [step()]}.
add(#{path := Path, before := Before} = Step, Files) ->
    Steps =
        case Files of
            #{Path := [#{'after' := Before} | _] = Earlier} ->
                [Step | lists:sublist(Earlier, ?MAX_STEPS - 1)];
            _ ->
                [Step]
        end,
    Files#{Path => Steps}.

-spec questions([step()], content(), content()) -> [question()] | unknown.
questions([#{'after' := Now} | _] = Steps, Committed, Now) when
    Committed =/= Now, not is_tuple(Now), not is_tuple(Committed)
->
    since(Steps, Committed, []);
questions(_Steps, _Committed, _Now) ->
    unknown.

%% Back to the save that found the file as the commit has it.
-spec since([step()], content(), [question()]) -> [question()] | unknown.
since([#{before := Committed, questions := Of} | _], Committed, Found) ->
    lists:usort(Of ++ Found);
since([#{questions := Of} | Earlier], Committed, Found) ->
    since(Earlier, Committed, Of ++ Found);
since([], _Committed, _Found) ->
    unknown.
