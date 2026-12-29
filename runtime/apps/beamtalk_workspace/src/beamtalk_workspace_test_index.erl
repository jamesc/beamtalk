%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_test_index).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
What is in the project's test files, for the IDE (BT-7374).

A workspace starts without its tests: loading them compiles them, which takes a while in a big
project, and they stay in memory. So this process reads the files of `test/`: the classes, their
methods, and what these send and name. The compiler parses each file; nothing is compiled, loaded or
run.

The files are read when `known/0` is first asked, in a process of its own at low priority, and
nobody waits for it: until all are read, the answer says `reading`. When the compiler can't be asked,
it says `failed`, and a call some seconds later tries again. Each call compares the files on
disk with those that were read, so an answer that says `ready` is about the files as they are.

A class that is loaded is here too, as its file has it.
""".

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, known/0, read_class/1, files_for/1]).
%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-ifdef(TEST).
-export([compare/1]).
-endif.

-type method() :: #{
    selector := binary(),
    class_side := boolean(),
    line := pos_integer(),
    %% Each selector that it sends, with the first line that does.
    sends := #{binary() => pos_integer()}
}.
-type class() :: #{
    name := binary(),
    superclass := binary() | undefined,
    file := binary(),
    line := pos_integer(),
    abstract := boolean(),
    comment := binary(),
    references := [binary()],
    methods := [method()]
}.
-type known() :: #{
    state := reading | ready | failed,
    classes := [class()],
    %% The files with an error, of which not everything is known.
    broken := [binary()],
    %% The files with more than classes, which others can need without naming a class of theirs, and
    %% the classes that this names.
    shared := #{binary() => [binary()]}
}.
-export_type([known/0, class/0, method/0]).

-type stamp() :: beamtalk_workspace_project_files:file_stamp().
-type outline() :: #{complete := boolean(), shared := none | [binary()], classes := [class()]}.

-record(state, {
    files = #{} :: #{string() => {stamp(), outline()}},
    reader = none :: none | {pid(), reference()},
    %% When reading last stopped before its end.
    failed = never :: never | integer(),
    %% How often the compiler gave no answer for a file. Such a file is read after the others, so
    %% that it doesn't keep them from being read.
    unanswered = #{} :: #{string() => pos_integer()}
}).

-define(CALL_TIMEOUT_MS, 5000).
%% How long after a failure the next call tries again.
-define(RETRY_AFTER_MS, 5000).
%% How often `files_for/1` asks while the files are read.
-define(WAIT_MS, 50).

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
What is known of the project's tests now. While it says `reading`, ask again a moment later.
""".
-spec known() -> known().
known() ->
    gen_server:call(?MODULE, known, ?CALL_TIMEOUT_MS).

-doc """
The class `Name` as its test file has it now, with the text of the class and its methods. `none` when
no file is known to have it.
""".
-spec read_class(binary()) -> {ok, #{file := binary(), class := map()}} | none.
read_class(Name) ->
    #{classes := Classes} = known(),
    maybe
        [#{file := File} | _] ?= [Class || #{name := N} = Class <- Classes, N =:= Name],
        {ok, Source} ?= file:read_file(File),
        {ok, #{classes := InFile}} ?= beamtalk_compiler:outline_source(Source),
        [Class | _] ?= [Class || #{name := N} = Class <- InFile, N =:= Name],
        {ok, #{file => File, class => Class}}
    else
        _ -> none
    end.

-doc """
The test files that the class `Name` needs, its own first: those of its superclasses and of the
classes that these name, and what else could be needed. Waits until all files are read. `unknown`
when no test file has the class, `unreadable` when the files can't be read now.
""".
-spec files_for(binary()) -> {ok, [binary()]} | unknown | unreadable.
files_for(Name) ->
    case known() of
        #{state := reading} ->
            timer:sleep(?WAIT_MS),
            files_for(Name);
        #{state := failed} ->
            unreadable;
        #{state := ready, classes := Classes, shared := Shared} ->
            Needs = maps:groups_from_list(
                fun(#{name := N}) -> N end,
                fun(#{file := File, superclass := Superclass, references := References}) ->
                    {File, [Superclass | References]}
                end,
                Classes
            ),
            SharedFiles = maps:keys(Shared),
            InShared = [N || #{name := N, file := File} <- Classes, is_map_key(File, Shared)],
            FromShared = lists:append([Name | InShared], lists:append(maps:values(Shared))),
            case Needs of
                #{Name := [{File, _} | _]} ->
                    Files = needed(FromShared, Needs, #{}, SharedFiles),
                    {ok, [File | lists:usort(Files) -- [File]]};
                #{} ->
                    unknown
            end
    end.

-spec needed([binary() | undefined], Needs, #{binary() => true}, [binary()]) -> [binary()] when
    Needs :: #{binary() => [{binary(), [binary() | undefined]}]}.
needed([], _Needs, _Seen, Files) ->
    Files;
needed([Name | Rest], Needs, Seen, Files) ->
    case Needs of
        #{Name := Found} when not is_map_key(Name, Seen) ->
            {In, More} = lists:unzip(Found),
            needed(lists:append(More) ++ Rest, Needs, Seen#{Name => true}, In ++ Files);
        #{} ->
            needed(Rest, Needs, Seen, Files)
    end.

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    {ok, #state{}}.

handle_call(known, _From, State0) ->
    {ToRead, State1} = compare(State0),
    State = read(ToRead, State1),
    {reply, answer(ToRead, State), State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({read, Pid, Path, Read}, #state{reader = {Pid, _}} = State) ->
    #state{files = Files, unanswered = Unanswered} = State,
    {noreply, State#state{
        files = Files#{Path => Read}, unanswered = maps:remove(Path, Unanswered)
    }};
handle_info({unanswered, Pid, Path}, #state{reader = {Pid, _}, unanswered = Unanswered} = State) ->
    Counted = maps:update_with(Path, fun(Times) -> Times + 1 end, 1, Unanswered),
    {noreply, State#state{unanswered = Counted}};
handle_info({'DOWN', Ref, process, Pid, Reason}, #state{reader = {Pid, Ref}} = State) ->
    Reason =:= normal orelse
        ?LOG_WARNING(
            "Reading the project's test files stopped: ~ts",
            [beamtalk_error:format_text("~0tp", [Reason])]
        ),
    Failed =
        case Reason of
            normal -> never;
            _ -> erlang:monotonic_time(millisecond)
        end,
    {noreply, State#state{reader = none, failed = Failed}};
handle_info(_Info, State) ->
    {noreply, State}.

%%====================================================================
%% Which files to read
%%====================================================================

%% The files of the project that were not read yet, or not in this version. Forgets those that
%% are gone.
-spec compare(#state{}) -> {[{string(), calendar:datetime()}], #state{}}.
compare(#state{files = Files, unanswered = Unanswered} = State) ->
    {ToRead, Known} = lists:foldl(
        fun(#{path := Path, mtime := Mtime}, {ToReadIn, KnownIn}) ->
            case Files of
                #{Path := {Stamp, Outline}} ->
                    %% Before the file is compared: what is written to it later has another time.
                    Settled = beamtalk_workspace_project_files:settled_stamp(Stamp),
                    case beamtalk_workspace_project_files:is_current(Path, Stamp, Mtime) of
                        true -> {ToReadIn, KnownIn#{Path => {Settled, Outline}}};
                        false -> {[{Path, Mtime} | ToReadIn], KnownIn#{Path => {Stamp, Outline}}}
                    end;
                #{} ->
                    {[{Path, Mtime} | ToReadIn], KnownIn}
            end
        end,
        {[], #{}},
        test_files()
    ),
    Times = fun({Path, _}) -> maps:get(Path, Unanswered, 0) end,
    Sorted = lists:sort(fun(A, B) -> {Times(A), A} =< {Times(B), B} end, ToRead),
    {Sorted, State#state{files = Known}}.

-spec test_files() -> [beamtalk_workspace_project_files:found_file()].
test_files() ->
    case beamtalk_repl_paths:project_root() of
        {ok, Root} ->
            #{files := Files} = beamtalk_workspace_project_files:scan_tests(
                beamtalk_native_text:to_native(Root)
            ),
            Files;
        {error, _} ->
            []
    end.

%%====================================================================
%% Reading
%%====================================================================

-spec read([{string(), calendar:datetime()}], #state{}) -> #state{}.
read([_ | _] = ToRead, #state{reader = none, failed = Failed} = State) ->
    case is_integer(Failed) andalso erlang:monotonic_time(millisecond) - Failed < ?RETRY_AFTER_MS of
        true -> State;
        false -> start_reader(ToRead, State)
    end;
read(_ToRead, State) ->
    State.

-spec start_reader([{string(), calendar:datetime()}], #state{}) -> #state{}.
start_reader(ToRead, State) ->
    Index = self(),
    Reader = spawn_opt(
        fun() ->
            beamtalk_logging_config:set_domain(runtime),
            lists:foreach(fun({Path, Mtime}) -> read_file(Path, Mtime, Index) end, ToRead)
        end,
        [monitor, {priority, low}]
    ),
    State#state{reader = Reader, failed = never}.

-spec read_file(string(), calendar:datetime(), pid()) -> ok.
read_file(Path, Mtime, Index) ->
    Read =
        case beamtalk_workspace_project_files:read_stamped(Path, Mtime) of
            {ok, Source, Stamp} ->
                case beamtalk_primitive:is_utf8(Source) of
                    true -> {Stamp, outline(Path, Source, Index)};
                    false -> {Stamp, #{complete => false, shared => none, classes => []}}
                end;
            %% Not to be read, or gone since: then the next call finds it no more.
            {error, _} ->
                {Mtime, #{complete => false, shared => none, classes => []}}
        end,
    Index ! {read, self(), Path, Read},
    ok.

-spec outline(string(), binary(), pid()) -> outline().
outline(Path, Source, Index) ->
    File = beamtalk_native_text:from_native(Path),
    case beamtalk_compiler:outline_source(Source) of
        {ok, #{
            complete := Complete, shared := Shared, references := References, classes := Classes
        }} ->
            #{
                complete => Complete,
                shared =>
                    case Shared of
                        true -> [copy(Reference) || Reference <- References];
                        false -> none
                    end,
                classes => [kept(Class, File) || Class <- Classes]
            };
        {error, Reason, Message} when
            Reason =:= noproc; Reason =:= timeout; Reason =:= port_error
        ->
            %% The compiler has no time or is not there. It is asked again with the next call.
            Index ! {unanswered, self(), Path},
            exit({compiler, Path, Reason, Message});
        {error, _, _} ->
            #{complete => false, shared => none, classes => []}
    end.

%% Without the texts. What is kept is copied, as it would otherwise keep the whole answer.
-spec kept(map(), binary()) -> class().
kept(#{methods := Methods, references := References} = Class, File) ->
    #{
        name => copy(maps:get(name, Class)),
        superclass =>
            case Class of
                #{superclass := Superclass} -> copy(Superclass);
                #{} -> undefined
            end,
        file => File,
        line => maps:get(line, Class),
        abstract => maps:get(abstract, Class),
        comment => copy(beamtalk_repl_row:first_line(maps:get(comment, Class))),
        references => [copy(Reference) || Reference <- References],
        methods => [
            #{
                selector => copy(Selector),
                class_side => ClassSide,
                line => Line,
                sends => lists:foldr(
                    fun(#{selector := Sent, line := At}, Acc) -> Acc#{copy(Sent) => At} end,
                    #{},
                    Sends
                )
            }
         || #{selector := Selector, class_side := ClassSide, line := Line, sends := Sends} <-
                Methods
        ]
    }.

-spec copy(binary()) -> binary().
copy(Text) -> binary:copy(Text).

-spec answer([{string(), calendar:datetime()}], #state{}) -> known().
answer(ToRead, #state{files = Files, reader = Reader}) ->
    Outlines = [{Path, Outline} || Path := {_, Outline} <- maps:iterator(Files, ordered)],
    #{
        state =>
            case {ToRead, Reader} of
                {[], _} -> ready;
                {[_ | _], none} -> failed;
                {[_ | _], _} -> reading
            end,
        classes => [Class || {_, #{classes := Classes}} <- Outlines, Class <- Classes],
        broken => [
            beamtalk_native_text:from_native(Path)
         || {Path, #{complete := false}} <- Outlines
        ],
        shared =>
            #{
                beamtalk_native_text:from_native(Path) => References
             || {Path, #{shared := References}} <- Outlines, is_list(References)
            }
    }.
