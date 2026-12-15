%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_datetime).

%%% **DDD Context:** Object System Context

-moduledoc """
DateTime class implementation — date/time via Erlang calendar/os modules.

Provides class-side constructors for creating UTC or fixed-offset datetime
values and instance methods for access, arithmetic, comparison, formatting,
and parsing.

DateTime objects are represented as tagged maps:
```
#{
  '$beamtalk_class' => 'DateTime',
  year          => integer(),
  month         => 1..12,
  day           => 1..31,
  hour          => 0..23,
  minute        => 0..59,
  second        => 0..59,
  offsetMinutes => integer()   %% UTC offset of the wall-clock fields above
}
```

`year`..`second` are the *wall-clock* fields as given (or parsed); they are
NOT normalized to UTC. `offsetMinutes` records the UTC offset that the
wall-clock fields are expressed in (0 for UTC/`Z`). The instant a DateTime
represents is `wall_clock_as_gregorian_seconds - offsetMinutes * 60`, so
comparisons and arithmetic (`asTimestamp`, `<`, `diffSeconds:`, ...) always
compare/operate on the underlying instant, never on the raw wall-clock
fields directly.

**Timezone scope decision:** only fixed UTC offsets are supported
(`offsetMinutes`, `toOffset:`). OTP ships no IANA tzdata, so named
timezones (e.g. `"America/New_York"`, with DST rules) are out of scope for
this module — callers that need a named zone's offset must supply it
(e.g. from a browser's `Intl.DateTimeFormat` or a server-side tzdata
lookup) and pass it to `toOffset:`. Revisit if/when a tzdata dependency is
adopted.
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

%% Class methods
-export([now/0, 'monotonicNow'/0]).
-export([year/3, year/6, year/7]).
-export([fromTimestamp/1, fromString/1]).
-export([parse/2]).

%% Instance methods
-export([year/1, month/1, day/1, weekday/1, hour/1, minute/1, second/1, 'offsetMinutes'/1]).
-export(['asTimestamp'/1, 'asString'/1, 'printString'/1]).
-export([addSeconds/2, addDays/2, addDuration/2, diffSeconds/2]).
-export([
    '<'/2,
    '>'/2,
    '=<'/2,
    '>='/2,
    '=:='/2,
    '/='/2,
    '-'/2,
    '<='/2,
    'sameInstant'/2,
    'differentInstant'/2
]).
-export(['toUtc'/1, toOffset/2, format/2]).

%% Entry points for (Erlang beamtalk_datetime) dispatch — also the functions
%% `self delegate` actually calls for keyword selectors (first keyword,
%% colon stripped; see docs/beamtalk-native-erlang.md "The naming rule").
-export([subtract/2]).
-export([lt/2, gt/2, lte/2, gte/2, eql/2, neq/2, sneq/2]).

-type field() :: year | month | day | hour | minute | second.
-type t() :: #{?BT_CLASS_TAG_KEY := 'DateTime', atom() => term()}.
-export_type([t/0]).

%% Gregorian seconds at Unix epoch (1970-01-01 00:00:00)
-define(EPOCH_GREGORIAN, 62167219200).
%% Year used by parse:format: when the pattern has no year token (BT-5030).
-define(DEFAULT_PARSE_YEAR, 1970).
%% Longest accepted run of one pattern letter (e.g. `yyyy`); also bounds the
%% `\\d{N}` quantifier, which `re` rejects past 65535.
-define(MAX_PATTERN_RUN, 9).

%%% ============================================================================
%%% Class Methods — Constructors
%%% ============================================================================

-doc "Current UTC time as a DateTime.".
-spec now() -> t().
now() ->
    {{Y, Mo, D}, {H, Mi, S}} = calendar:universal_time(),
    make_datetime(Y, Mo, D, H, Mi, S).

-doc "Monotonic clock value in nanoseconds (Integer, not a DateTime).".
-spec 'monotonicNow'() -> integer().
'monotonicNow'() ->
    erlang:monotonic_time(nanosecond).

-doc "Construct a DateTime from year, month, day (time defaults to 00:00:00).".
-spec year(integer(), Month :: integer(), Day :: integer()) -> t().
year(Y, Mo, D) when is_integer(Y), is_integer(Mo), is_integer(D) ->
    validate_date(Y, Mo, D, 'year:month:day:'),
    make_datetime(Y, Mo, D, 0, 0, 0);
year(_, _, _) ->
    beamtalk_error:raise_type_error(
        'DateTime', 'year:month:day:', <<"Arguments must be Integers">>
    ).

-doc "Construct a DateTime from year, month, day, hour, minute, second.".
-spec year(
    integer(),
    Month :: integer(),
    Day :: integer(),
    Hour :: integer(),
    Minute :: integer(),
    Second :: integer()
) -> t().
year(Y, Mo, D, H, Mi, S) when
    is_integer(Y),
    is_integer(Mo),
    is_integer(D),
    is_integer(H),
    is_integer(Mi),
    is_integer(S)
->
    validate_date(Y, Mo, D, 'year:month:day:hour:minute:second:'),
    validate_time(H, Mi, S, 'year:month:day:hour:minute:second:'),
    make_datetime(Y, Mo, D, H, Mi, S);
year(_, _, _, _, _, _) ->
    beamtalk_error:raise_type_error(
        'DateTime', 'year:month:day:hour:minute:second:', <<"Arguments must be Integers">>
    ).

-doc """
Construct a DateTime from year, month, day, hour, minute, second, and a
fixed UTC offset (in minutes; e.g. 120 for `+02:00`, -300 for `-05:00`).

The wall-clock fields are stored as given (not normalized to UTC) — use
`toUtc` to convert to the equivalent UTC representation.

## Examples
```beamtalk
DateTime year: 2026 month: 7 day: 25 hour: 14 minute: 30 second: 0 offsetMinutes: 120
// => DateTime(2026-07-25T14:30:00+02:00)
```
""".
-spec year(
    integer(),
    Month :: integer(),
    Day :: integer(),
    Hour :: integer(),
    Minute :: integer(),
    Second :: integer(),
    OffsetMinutes :: integer()
) -> t().
year(Y, Mo, D, H, Mi, S, Off) when
    is_integer(Y),
    is_integer(Mo),
    is_integer(D),
    is_integer(H),
    is_integer(Mi),
    is_integer(S),
    is_integer(Off)
->
    validate_date(Y, Mo, D, 'year:month:day:hour:minute:second:offsetMinutes:'),
    validate_time(H, Mi, S, 'year:month:day:hour:minute:second:offsetMinutes:'),
    validate_offset(Off, 'year:month:day:hour:minute:second:offsetMinutes:'),
    make_datetime(Y, Mo, D, H, Mi, S, Off);
year(_, _, _, _, _, _, _) ->
    beamtalk_error:raise_type_error(
        'DateTime',
        'year:month:day:hour:minute:second:offsetMinutes:',
        <<"Arguments must be Integers">>
    ).

-doc "Construct a DateTime from a Unix epoch timestamp (seconds); UTC (offsetMinutes 0).".
-spec fromTimestamp(integer()) -> t().
fromTimestamp(Ts) when is_integer(Ts) ->
    from_timestamp_with_offset(Ts, 0, 'fromTimestamp:');
fromTimestamp(_) ->
    beamtalk_error:raise_type_error(
        'DateTime', 'fromTimestamp:', <<"Argument must be an Integer (Unix epoch seconds)">>
    ).

-doc """
Parse a strict ISO 8601 string into a DateTime.

Accepts an optional UTC offset suffix: `Z` (UTC), or `+HH:MM`/`-HH:MM`. The
parsed wall-clock fields and offset round-trip through `asString`.

## Examples
```beamtalk
DateTime fromString: "2026-07-25T14:30:00+02:00"
// => DateTime(2026-07-25T14:30:00+02:00)
```
""".
-spec fromString(binary() | beamtalk_string:t()) -> t().
%% BT-4173: strings arrive tagged from Beamtalk — unwrap to bytes.
fromString(Arg) ->
    Str = string_arg(Arg, 'DateTime class', 'fromString:', 1, str),
    case parse_iso8601(Str) of
        {ok, Y, Mo, D, H, Mi, S, Off} ->
            validate_offset(Off, 'fromString:'),
            make_datetime(Y, Mo, D, H, Mi, S, Off);
        error ->
            beamtalk_error:raise_type_error(
                'DateTime',
                'fromString:',
                <<"Expected ISO 8601 format: YYYY-MM-DDThh:mm:ss(Z|+hh:mm|-hh:mm)">>
            )
    end.

-doc """
Parse `Str` using the pattern language documented at `format:` (the inverse
of `format:`).

Returns `Result ok: dateTime` on success, `Result error:` if `Str` doesn't
match `Pattern` or the parsed fields form an invalid date/time (e.g. month
13). Fields absent from the pattern default to: year 1970 (the Unix epoch year, not a leap year, so `02-29` with
`MM-dd` is rejected), month 1, day 1,
hour/minute/second 0. The pattern has no offset token, so the result is
always UTC (offsetMinutes 0) — this is a fallible, Result-based counterpart
to the exception-raising `fromString:`.

## Examples
```beamtalk
DateTime parse: "2026-07-25 14:30:00" format: "yyyy-MM-dd HH:mm:ss"
// => Result ok: DateTime(2026-07-25T14:30:00Z)
(DateTime parse: "not a date" format: "yyyy-MM-dd") isOk
// => false
```
""".
-spec parse(binary() | beamtalk_string:t(), binary() | beamtalk_string:t()) ->
    beamtalk_result:t().
parse(StrArg, PatternArg) ->
    Str = string_arg(StrArg, 'DateTime class', 'parse:format:', 1, str),
    Pattern = string_arg(PatternArg, 'DateTime class', 'parse:format:', 2, pattern),
    case parse_with_pattern(Str, Pattern) of
        {ok, Y, Mo, D, H, Mi, S} ->
            beamtalk_result:from_tagged_tuple({ok, make_datetime(Y, Mo, D, H, Mi, S, 0)});
        {error, Hint} ->
            Error0 = beamtalk_error:new(parse_error, 'DateTime'),
            Error1 = beamtalk_error:with_selector(Error0, 'parse:format:'),
            Error2 = beamtalk_error:with_hint(Error1, Hint),
            beamtalk_result:from_tagged_tuple({error, Error2})
    end.

%%% ============================================================================
%%% Instance Methods — Accessors
%%% ============================================================================

-spec year(t()) -> integer().
year(#{year := V}) -> V.

-spec month(t()) -> integer().
month(#{month := V}) -> V.

-spec day(t()) -> integer().
day(#{day := V}) -> V.

-doc "ISO day of the week of the wall-clock date: Monday=1 .. Sunday=7.".
-spec weekday(t()) -> 1..7.
weekday(#{year := Y, month := M, day := D}) -> calendar:day_of_the_week(Y, M, D).

-spec hour(t()) -> integer().
hour(#{hour := V}) -> V.

-spec minute(t()) -> integer().
minute(#{minute := V}) -> V.

-spec second(t()) -> integer().
second(#{second := V}) -> V.

-doc "UTC offset (in minutes) of this DateTime's wall-clock fields (0 for UTC).".
-spec 'offsetMinutes'(t()) -> integer().
'offsetMinutes'(Self) -> maps:get(offsetMinutes, Self, 0).

%%% ============================================================================
%%% Instance Methods — Conversion
%%% ============================================================================

-doc "Convert to Unix epoch timestamp (seconds) — the instant, honoring offsetMinutes.".
-spec 'asTimestamp'(t()) -> integer().
'asTimestamp'(
    #{
        year := Y,
        month := Mo,
        day := D,
        hour := H,
        minute := Mi,
        second := S
    } = Self
) ->
    Off = maps:get(offsetMinutes, Self, 0),
    GregSec = calendar:datetime_to_gregorian_seconds({{Y, Mo, D}, {H, Mi, S}}),
    GregSec - ?EPOCH_GREGORIAN - (Off * 60).

-doc "Format as ISO 8601 string, with a `Z` suffix for UTC or a `+hh:mm`/`-hh:mm` offset suffix.".
-spec 'asString'(t()) -> beamtalk_string:t().
'asString'(
    #{
        year := Y,
        month := Mo,
        day := D,
        hour := H,
        minute := Mi,
        second := S
    } = Self
) ->
    Off = maps:get(offsetMinutes, Self, 0),
    DatePart = io_lib:format(
        "~4..0B-~2..0B-~2..0BT~2..0B:~2..0B:~2..0B",
        [Y, Mo, D, H, Mi, S]
    ),
    beamtalk_primitive:string_from_binary(iolist_to_binary([DatePart, format_offset_suffix(Off)])).

-doc "Convert to the equivalent UTC (offsetMinutes 0) DateTime, same instant.".
-spec 'toUtc'(t()) -> t().
'toUtc'(Self) ->
    from_timestamp_with_offset('asTimestamp'(Self), 0, 'toUtc').

-doc """
Convert to an equivalent DateTime expressed at a different fixed UTC offset
(in minutes). Represents the same instant; only the wall-clock fields and
offsetMinutes change.

## Examples
```beamtalk
(DateTime fromString: "2026-07-25T12:30:00Z") toOffset: 120
// => DateTime(2026-07-25T14:30:00+02:00)
```
""".
-spec toOffset(t(), OffsetMinutes :: integer()) -> t().
toOffset(Self, Off) when is_integer(Off) ->
    validate_offset(Off, 'toOffset:'),
    from_timestamp_with_offset('asTimestamp'(Self), Off, 'toOffset:');
toOffset(_, _) ->
    beamtalk_error:raise_type_error(
        'DateTime', 'toOffset:', <<"Argument must be an Integer (offset minutes)">>
    ).

-doc "Human-readable representation.".
-spec 'printString'(t()) -> beamtalk_string:t().
'printString'(Self) ->
    {beamtalk_string, Inner} = 'asString'(Self),
    beamtalk_primitive:string_from_binary(iolist_to_binary([<<"DateTime(">>, Inner, <<")">>])).

-doc """
Format the wall-clock fields using a documented pattern language (a small
subset of CLDR/strftime-style date-time patterns; see also `parse:format:`).

Recognized pattern letters — a run of N identical letters (at most 9; a longer
run raises `type_error`) controls width:
- `y`/`yy`/`yyyy` — year: unpadded / last-2-digits / zero-padded to N digits.
- `M`/`MM`, `d`/`dd`, `H`/`HH`, `m`/`mm`, `s`/`ss` — month, day, hour (24h),
  minute, second: unpadded / zero-padded to N digits.
Any other character (`-`, `:`, `T`, ` `, ...) is copied through literally.

This pattern language has **no UTC-offset token** — use `asString`/
`fromString:` for offset-aware ISO 8601 formatting/parsing. For
`parse:format:`, put a literal separator between two adjacent unpadded
numeric tokens (e.g. `M/d`, not `Md`) — without one, an unpadded field's
`\\d{1,N}` regex greedily consumes digits belonging to its neighbor.
`yy` always parses as `2000 + NN`; it does not round-trip years outside
2000-2099 — use `yyyy` for those.

## Examples
```beamtalk
(DateTime year: 2026 month: 7 day: 25 hour: 14 minute: 30 second: 0)
  format: "yyyy-MM-dd HH:mm:ss"
// => "2026-07-25 14:30:00"
```
""".
-spec format(t(), Pattern :: binary() | beamtalk_string:t()) -> beamtalk_string:t().
format(Self, PatternArg) ->
    Pattern = string_arg(PatternArg, 'DateTime', 'format:', 1, pattern),
    Tokens = tokenize_pattern(Pattern, 'format:'),
    beamtalk_primitive:string_from_binary(
        iolist_to_binary([render_pattern_token(Token, Self) || Token <- Tokens])
    ).

%%% ============================================================================
%%% Instance Methods — Arithmetic
%%% ============================================================================

-doc "Add seconds, return new DateTime. Preserves self's offsetMinutes.".
-spec addSeconds(t(), Secs :: integer()) -> t().
addSeconds(Self, Secs) when is_integer(Secs) ->
    add_seconds(Self, Secs, 'addSeconds:');
addSeconds(_, _) ->
    beamtalk_error:raise_type_error('DateTime', 'addSeconds:', <<"Argument must be an Integer">>).

-doc "Add days, return new DateTime.".
-spec addDays(t(), Days :: integer()) -> t().
addDays(Self, Days) when is_integer(Days) ->
    add_seconds(Self, Days * 86400, 'addDays:');
addDays(_, _) ->
    beamtalk_error:raise_type_error('DateTime', 'addDays:', <<"Argument must be an Integer">>).

-doc """
Add a Duration, return a new DateTime.

DateTime has second resolution; any sub-second milliseconds in the
Duration are truncated toward zero.
""".
-spec addDuration(t(), beamtalk_duration:t()) -> t().
addDuration(Self, #{?BT_CLASS_TAG_KEY := 'Duration'} = D) ->
    add_seconds(Self, beamtalk_duration:'asSeconds'(D), 'addDuration:');
addDuration(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', 'addDuration:', 1, d, 'Duration', Other).

-doc """
Difference between two DateTimes as a Duration.

`A - B` is positive when A is later than B.
""".
-spec '-'(t(), t()) -> beamtalk_duration:t().
'-'(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    beamtalk_duration:seconds(diffSeconds(Self, Other));
'-'(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '-', 1, other, 'DateTime', Other).

-doc "Difference in seconds between this and another DateTime.".
-spec diffSeconds(t(), t()) -> integer().
diffSeconds(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) - 'asTimestamp'(Other);
diffSeconds(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', 'diffSeconds:', 1, other, 'DateTime', Other).

%%% ============================================================================
%%% Instance Methods — Comparison
%%% ============================================================================

-spec '<'(t(), t()) -> boolean().
'<'(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) < 'asTimestamp'(Other);
'<'(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '<', 1, other, 'DateTime', Other).

-spec '>'(t(), t()) -> boolean().
'>'(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) > 'asTimestamp'(Other);
'>'(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '>', 1, other, 'DateTime', Other).

-spec '=<'(t(), t()) -> boolean().
'=<'(Self, Other) -> less_or_equal(Self, Other).

-spec '>='(t(), t()) -> boolean().
'>='(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) >= 'asTimestamp'(Other);
'>='(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '>=', 1, other, 'DateTime', Other).

%% Beamtalk spells "less-or-equal" `<=`, not `=<` — this is the same-named
%% function `self delegate` needs to reach for the `<=` method (a quoted
%% atom is a valid Erlang function name for any selector, operators included).
-spec '<='(t(), t()) -> boolean().
'<='(Self, Other) -> less_or_equal(Self, Other).

%% One implementation for `<=` and its Erlang spelling `=<`; a wrong argument
%% is reported under the selector the user wrote, `<=`.
-spec less_or_equal(t(), term()) -> boolean().
less_or_equal(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) =< 'asTimestamp'(Other);
less_or_equal(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '<=', 1, other, 'DateTime', Other).

-spec '=:='(t(), t()) -> boolean().
'=:='(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) =:= 'asTimestamp'(Other);
'=:='(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '=:=', 1, other, 'DateTime', Other).

-spec '/='(t(), t()) -> boolean().
'/='(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) /= 'asTimestamp'(Other);
'/='(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '/=', 1, other, 'DateTime', Other).

%%% ============================================================================
%%% FFI Shims — (Erlang beamtalk_datetime) dispatch
%%% ============================================================================
%%
%% selector_to_function/1 extracts the first keyword segment as the function name.
%% The operator selectors have no valid Erlang function name, so these shims
%% bridge the FFI names to the operator-named implementations.

%% `subtract:with:` → strips to `subtract`, arity 2 (DateTime difference)
-spec subtract(t(), t()) -> beamtalk_duration:t().
subtract(Self, Other) -> '-'(Self, Other).

%% `lt:with:` → strips to `lt`, arity 2
-spec lt(t(), t()) -> boolean().
lt(Self, Other) -> '<'(Self, Other).

%% `gt:with:` → strips to `gt`, arity 2
-spec gt(t(), t()) -> boolean().
gt(Self, Other) -> '>'(Self, Other).

%% `lte:with:` → strips to `lte`, arity 2
-spec lte(t(), t()) -> boolean().
lte(Self, Other) -> '=<'(Self, Other).

%% `gte:with:` → strips to `gte`, arity 2
-spec gte(t(), t()) -> boolean().
gte(Self, Other) -> '>='(Self, Other).

%% `eql:with:` → strips to `eql`, arity 2
-spec eql(t(), t()) -> boolean().
eql(Self, Other) -> '=:='(Self, Other).

%% `sameInstant:` → strips to `sameInstant`, arity 2
-spec 'sameInstant'(t(), t()) -> boolean().
'sameInstant'(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) =:= 'asTimestamp'(Other);
'sameInstant'(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', 'sameInstant:', 1, other, 'DateTime', Other).

%% `differentInstant:` → strips to `differentInstant`, arity 2. Its own
%% function (not `not sameInstant:`) so a wrong argument names `differentInstant:`.
-spec 'differentInstant'(t(), t()) -> boolean().
'differentInstant'(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) =/= 'asTimestamp'(Other);
'differentInstant'(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', 'differentInstant:', 1, other, 'DateTime', Other).

%% `neq:with:` → strips to `neq`, arity 2
-spec neq(t(), t()) -> boolean().
neq(Self, Other) -> '/='(Self, Other).

%% `sneq:with:` → strips to `sneq`, arity 2 (strict inequality)
-spec sneq(t(), t()) -> boolean().
sneq(Self, #{?BT_CLASS_TAG_KEY := 'DateTime'} = Other) ->
    'asTimestamp'(Self) =/= 'asTimestamp'(Other);
sneq(_, Other) ->
    beamtalk_error:raise_arg_type('DateTime', '=/=', 1, other, 'DateTime', Other).

%%% ============================================================================
%%% Internal Functions
%%% ============================================================================

-spec make_datetime(
    integer(),
    integer(),
    integer(),
    integer(),
    integer(),
    integer()
) -> t().
make_datetime(Y, Mo, D, H, Mi, S) ->
    make_datetime(Y, Mo, D, H, Mi, S, 0).

-spec make_datetime(
    integer(),
    integer(),
    integer(),
    integer(),
    integer(),
    integer(),
    integer()
) -> t().
make_datetime(Y, Mo, D, H, Mi, S, Off) ->
    #{
        ?BT_CLASS_TAG_KEY => 'DateTime',
        year => Y,
        month => Mo,
        day => D,
        hour => H,
        minute => Mi,
        second => S,
        offsetMinutes => Off
    }.

-doc "Add `Secs` seconds to `Self`, preserving its offset; `Selector` names the caller in errors.".
%% The bytes of a String argument, or the one ADR 0160 `type_error` naming the
%% selector the user called.
-spec string_arg(term(), atom(), atom(), pos_integer(), atom()) -> binary().
string_arg(Arg, Class, Selector, N, ParamName) ->
    case beamtalk_text:unwrap(Arg) of
        {ok, Bin} ->
            Bin;
        error ->
            beamtalk_error:raise_arg_type(Class, Selector, N, ParamName, 'String | Binary', Arg)
    end.

-spec add_seconds(t(), integer(), atom()) -> t().
add_seconds(Self, Secs, Selector) ->
    Ts = 'asTimestamp'(Self) + Secs,
    Off = maps:get(offsetMinutes, Self, 0),
    from_timestamp_with_offset(Ts, Off, Selector).

-doc "Build a DateTime for the instant `Ts` (Unix epoch seconds), expressed at `OffsetMinutes`.".
-spec from_timestamp_with_offset(integer(), integer(), atom()) -> t().
from_timestamp_with_offset(Ts, OffsetMinutes, Selector) ->
    GregSec = Ts + ?EPOCH_GREGORIAN + (OffsetMinutes * 60),
    GregSec >= 0 orelse
        beamtalk_error:raise_type_error(
            'DateTime',
            Selector,
            <<"Wall-clock date at this offset falls before year 0, the earliest DateTime">>
        ),
    {{Y, Mo, D}, {H, Mi, S}} = calendar:gregorian_seconds_to_datetime(GregSec),
    make_datetime(Y, Mo, D, H, Mi, S, OffsetMinutes).

-spec format_offset_suffix(integer()) -> binary().
format_offset_suffix(0) ->
    <<"Z">>;
format_offset_suffix(Off) ->
    Sign =
        case Off < 0 of
            true -> $-;
            false -> $+
        end,
    Abs = abs(Off),
    HH = Abs div 60,
    MM = Abs rem 60,
    beamtalk_error:chars_to_binary(io_lib:format("~c~2..0B:~2..0B", [Sign, HH, MM])).

-spec validate_date(integer(), integer(), integer(), atom()) -> ok.
validate_date(Y, Mo, D, Selector) ->
    case calendar:valid_date(Y, Mo, D) of
        true ->
            ok;
        false ->
            Msg = beamtalk_error:chars_to_binary(
                io_lib:format("Invalid date: ~tp-~tp-~tp", [Y, Mo, D])
            ),
            beamtalk_error:raise_type_error('DateTime', Selector, Msg)
    end.

-spec validate_time(integer(), integer(), integer(), atom()) -> ok.
validate_time(H, Mi, S, _Selector) when
    H >= 0, H =< 23, Mi >= 0, Mi =< 59, S >= 0, S =< 59
->
    ok;
validate_time(H, Mi, S, Selector) ->
    Msg = beamtalk_error:chars_to_binary(io_lib:format("Invalid time: ~tp:~tp:~tp", [H, Mi, S])),
    beamtalk_error:raise_type_error('DateTime', Selector, Msg).

-spec validate_offset(integer(), atom()) -> ok.
validate_offset(Off, _Selector) when is_integer(Off), Off >= -720, Off =< 840 ->
    ok;
validate_offset(Off, Selector) ->
    Msg = beamtalk_error:chars_to_binary(
        io_lib:format(
            "Invalid offsetMinutes: ~tp (must be within the real-world UTC offset range, -720 to +840, i.e. -12:00 to +14:00)",
            [Off]
        )
    ),
    beamtalk_error:raise_type_error('DateTime', Selector, Msg).

-spec parse_iso8601(binary()) ->
    {ok, integer(), integer(), integer(), integer(), integer(), integer(), integer()}
    | error.
parse_iso8601(Str) ->
    %% Accept YYYY-MM-DDThh:mm:ss with an optional Z or +hh:mm/-hh:mm offset suffix.
    case
        re:run(
            Str,
            <<"^(\\d{4})-(\\d{2})-(\\d{2})T(\\d{2}):(\\d{2}):(\\d{2})(Z|[+-]\\d{2}:\\d{2})?\\z">>,
            [{capture, all_but_first, binary}]
        )
    of
        {match, [YB, MoB, DB, HB, MiB, SB | OffCaptures]} ->
            %% NOTE: re:run/PCRE drops a trailing unmatched optional capture group
            %% entirely from the result list, rather than returning an empty
            %% binary for it — so OffCaptures is [] (no offset) or [OffB].
            OffB =
                case OffCaptures of
                    [] -> <<>>;
                    [B] -> B
                end,
            Y = binary_to_integer(YB),
            Mo = binary_to_integer(MoB),
            D = binary_to_integer(DB),
            H = binary_to_integer(HB),
            Mi = binary_to_integer(MiB),
            S = binary_to_integer(SB),
            case parse_offset_suffix(OffB) of
                {ok, Off} ->
                    case calendar:valid_date(Y, Mo, D) of
                        true when H >= 0, H =< 23, Mi >= 0, Mi =< 59, S >= 0, S =< 59 ->
                            {ok, Y, Mo, D, H, Mi, S, Off};
                        _ ->
                            error
                    end;
                error ->
                    error
            end;
        nomatch ->
            error
    end.

-spec parse_offset_suffix(binary()) -> {ok, integer()} | error.
parse_offset_suffix(<<>>) ->
    {ok, 0};
parse_offset_suffix(<<"Z">>) ->
    {ok, 0};
parse_offset_suffix(<<Sign, HHB:2/binary, $:, MMB:2/binary>>) when Sign =:= $+; Sign =:= $- ->
    HH = binary_to_integer(HHB),
    MM = binary_to_integer(MMB),
    case HH =< 23 andalso MM =< 59 of
        true ->
            Total = HH * 60 + MM,
            {ok,
                case Sign of
                    $+ -> Total;
                    $- -> -Total
                end};
        false ->
            error
    end;
parse_offset_suffix(_) ->
    error.

%%% ============================================================================
%%% Internal Functions — Pattern-based format:/parse:format:
%%% ============================================================================
%%
%% Pattern language: runs of the letters y/M/d/H/m/s (see `format:` doc for
%% semantics); any other character is a literal, copied through as-is on
%% format and matched exactly on parse. Deliberately has no offset token —
%% offset-aware round-trips go through asString/fromString: instead.

-spec tokenize_pattern(binary(), atom()) -> [{field(), pos_integer()} | {lit, binary()}].
tokenize_pattern(Pattern, Selector) ->
    group_pattern_chars(unicode:characters_to_list(Pattern), Selector).

-spec group_pattern_chars([non_neg_integer()], atom()) ->
    [{field(), pos_integer()} | {lit, binary()}].
group_pattern_chars([], _Selector) ->
    [];
group_pattern_chars([C | _] = Chars, Selector) when
    C =:= $y; C =:= $M; C =:= $d; C =:= $H; C =:= $m; C =:= $s
->
    {Run, Rest} = lists:splitwith(fun(X) -> X =:= C end, Chars),
    length(Run) =< ?MAX_PATTERN_RUN orelse
        beamtalk_error:raise_type_error(
            'DateTime',
            Selector,
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "Pattern letter '~tc' repeated ~B times (maximum ~B)",
                    [C, length(Run), ?MAX_PATTERN_RUN]
                )
            )
        ),
    [{pattern_field(C), length(Run)} | group_pattern_chars(Rest, Selector)];
group_pattern_chars(Chars, Selector) ->
    {Run, Rest} = lists:splitwith(
        fun(X) -> not lists:member(X, [$y, $M, $d, $H, $m, $s]) end, Chars
    ),
    [{lit, unicode:characters_to_binary(Run)} | group_pattern_chars(Rest, Selector)].

-spec pattern_field(non_neg_integer()) -> field().
pattern_field($y) -> year;
pattern_field($M) -> month;
pattern_field($d) -> day;
pattern_field($H) -> hour;
pattern_field($m) -> minute;
pattern_field($s) -> second.

-spec render_pattern_token({field(), pos_integer()} | {lit, binary()}, t()) -> iodata().
render_pattern_token({lit, Text}, _Self) ->
    Text;
render_pattern_token({year, Count}, #{year := Y}) ->
    format_year(Y, Count);
render_pattern_token({Field, Count}, Self) ->
    format_padded(maps:get(Field, Self), Count).

-spec format_year(integer(), pos_integer()) -> binary().
format_year(Y, 1) -> integer_to_binary(Y);
format_year(Y, 2) -> zero_pad(Y rem 100, 2);
format_year(Y, Count) -> zero_pad(Y, Count).

-spec format_padded(integer(), pos_integer()) -> binary().
format_padded(V, 1) -> integer_to_binary(V);
format_padded(V, Count) -> zero_pad(V, Count).

-spec zero_pad(integer(), pos_integer()) -> binary().
zero_pad(V, Width) ->
    FmtStr = "~" ++ integer_to_list(Width) ++ "..0B",
    beamtalk_error:chars_to_binary(io_lib:format(FmtStr, [V])).

-spec parse_with_pattern(binary(), binary()) ->
    {ok, integer(), integer(), integer(), integer(), integer(), integer()} | {error, binary()}.
parse_with_pattern(Str, Pattern) ->
    Tokens = tokenize_pattern(Pattern, 'parse:format:'),
    {Regex, Fields} = build_pattern_regex(Tokens),
    case re:run(Str, Regex, [{capture, all_but_first, binary}]) of
        {match, Captures} when length(Captures) =:= length(Fields) ->
            Defaults = #{
                year => ?DEFAULT_PARSE_YEAR,
                month => 1,
                day => 1,
                hour => 0,
                minute => 0,
                second => 0
            },
            FieldMap =
                lists:foldl(
                    fun({{Field, Count}, Cap}, Acc) ->
                        Acc#{Field => resolve_field_value(Field, Count, Cap)}
                    end,
                    Defaults,
                    lists:zip(Fields, Captures)
                ),
            #{year := Y, month := Mo, day := D, hour := H, minute := Mi, second := S} = FieldMap,
            case
                calendar:valid_date(Y, Mo, D) andalso
                    H >= 0 andalso H =< 23 andalso Mi >= 0 andalso Mi =< 59 andalso S >= 0 andalso
                    S =< 59
            of
                true -> {ok, Y, Mo, D, H, Mi, S};
                false -> {error, <<"Parsed date/time is out of range">>}
            end;
        _ ->
            {error, <<"Input does not match the given pattern">>}
    end.

-spec resolve_field_value(field(), pos_integer(), binary()) -> integer().
resolve_field_value(year, 2, Cap) -> 2000 + binary_to_integer(Cap);
resolve_field_value(_Field, _Count, Cap) -> binary_to_integer(Cap).

-spec build_pattern_regex([{field(), pos_integer()} | {lit, binary()}]) ->
    {binary(), [{field(), pos_integer()}]}.
build_pattern_regex(Tokens) ->
    {RegexParts, FieldsRev} =
        lists:foldl(
            fun
                ({lit, Text}, {RAcc, FAcc}) ->
                    {[RAcc, escape_regex(Text)], FAcc};
                ({Field, Count}, {RAcc, FAcc}) ->
                    {[RAcc, field_regex(Field, Count)], [{Field, Count} | FAcc]}
            end,
            {[], []},
            Tokens
        ),
    {iolist_to_binary([<<"^">>, RegexParts, <<"\\z">>]), lists:reverse(FieldsRev)}.

-spec field_regex(field(), pos_integer()) -> binary().
field_regex(year, 2) ->
    <<"(\\d{2})">>;
field_regex(year, Count) when Count >= 3 ->
    beamtalk_error:chars_to_binary(io_lib:format("(\\d{~B})", [Count]));
field_regex(year, _Count) ->
    <<"(\\d{1,9})">>;
field_regex(_Field, Count) when Count >= 2 ->
    beamtalk_error:chars_to_binary(io_lib:format("(\\d{~B})", [Count]));
field_regex(_Field, _Count) ->
    <<"(\\d{1,2})">>.

-spec escape_regex(binary()) -> binary().
escape_regex(Text) ->
    <<<<(escape_regex_char(C))/binary>> || <<C/utf8>> <= Text>>.

-spec escape_regex_char(non_neg_integer()) -> binary().
escape_regex_char(C) when
    C =:= $.;
    C =:= $^;
    C =:= $$;
    C =:= $*;
    C =:= $+;
    C =:= $?;
    C =:= $(;
    C =:= $);
    C =:= $[;
    C =:= $];
    C =:= ${;
    C =:= $};
    C =:= $|;
    C =:= $\\
->
    <<$\\, C/utf8>>;
escape_regex_char(C) ->
    <<C/utf8>>.
