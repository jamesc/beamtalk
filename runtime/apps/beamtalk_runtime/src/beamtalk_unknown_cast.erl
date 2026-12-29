%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_unknown_cast).

%%% **DDD Context:** Actor System Context

-moduledoc """
A cast that nobody understands (ADR 0172 §5 and §6).

`worker foo!` has no caller to hand an error to. If the actor has no method
`foo`, none of its code ran, so its state is as good as before and the mistake is
the sender's: it is **an error in the log, and the actor carries on**. The same
for a cast to a `Pid`, which is no actor reference and can't take one.

An error raised **inside** a method that a cast reached still crashes the actor
(ADR 0134), also a `doesNotUnderstand` raised there.

`beamtalk test` asks to be told (`report_to/1`), to fail the test in which one
was logged.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([handled/3, to_pid/2, report_to/1]).

-define(REPORT_KEY, {?MODULE, report_to}).

-type report() :: #{class := atom(), selector := atom()}.
-export_type([report/0]).

-doc """
Whether the failed cast of `Selector` was one that the actor doesn't understand,
which is then logged. `false` for every other failure: the caller crashes the
actor with it.

`Error` is the bare term of `safe_dispatch/3`'s `{error, Error, State}`. A
`#beamtalk_error{}` there is a lookup that found nothing: what a method raises
comes with its class and stacktrace, and a `^` that left through a block as its
own tuple.
""".
-spec handled(atom(), term(), map()) -> boolean().
handled(Selector, #beamtalk_error{kind = does_not_understand, selector = Selector}, State) ->
    Class = beamtalk_tagged_map:class_of(State),
    Source = beamtalk_actor_waits:arriving(),
    ?LOG_ERROR(
        "~ts does not understand '~ts', ~ts. It had no effect",
        [Class, Selector, source_text(Source)],
        #{class => Class, selector => Selector, source => Source, domain => [beamtalk, runtime]}
    ),
    report(#{class => Class, selector => Selector}),
    true;
handled(_Selector, _Error, _State) ->
    false.

-doc "Log a cast to a `Pid`: it is no actor reference, so the message goes nowhere.".
-spec to_pid(pid(), atom()) -> ok.
to_pid(Pid, Selector) ->
    ?LOG_ERROR(
        "~ts! was sent to a Pid and had no effect. "
        "Send it to the actor, or use send: for an Erlang process",
        [Selector],
        #{selector => Selector, receiver => Pid, domain => [beamtalk, runtime]}
    ),
    report(#{class => 'Pid', selector => Selector}).

-doc """
Call `Fun`, in the process that logs, for each one from now on. It must be an
external fun, because it is kept over reloads. `none` ends it.
""".
-spec report_to(fun((report()) -> term()) | none) -> ok.
report_to(none) ->
    _ = persistent_term:erase(?REPORT_KEY),
    ok;
report_to(Fun) when is_function(Fun, 1) ->
    persistent_term:put(?REPORT_KEY, Fun).

-spec source_text(beamtalk_actor_waits:source()) -> iodata().
source_text(cast) ->
    "sent with !";
source_text(later) ->
    "which a timer sent (after:)";
source_text({ended, Class}) ->
    ["sent because a watched ", atom_to_binary(Class), " ended (watch:then:)"];
source_text({answered, Class, Asked}) ->
    [
        "sent with the answer of ",
        atom_to_binary(Class),
        " to '",
        atom_to_binary(Asked),
        "' (ask:then:)"
    ].

-spec report(report()) -> ok.
report(Report) ->
    case persistent_term:get(?REPORT_KEY, none) of
        none ->
            ok;
        Fun ->
            _ = Fun(Report),
            ok
    end.
