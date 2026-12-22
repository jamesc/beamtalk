%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_option_keys).

%%% **DDD Context:** Object System Context

-moduledoc """
Refuses the keys of an options Dictionary that the receiver does not read
(BT-6933).

A key that is ignored leaves its option off without a word, so a misspelt
`cleanEnv` hands a child the whole environment, and a misspelt `#using` sends a
value as it is. Every place in the stdlib that reads a Dictionary of options
calls this with the keys it reads.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-export([check/4]).

-doc """
Answer `nil` when every key of `Options` is in `Known`, and raise an
`argument_error` otherwise. It names the first unknown key (in term order, so
the same Dictionary always reports the same one) and the known key nearest to
it, and its hint lists them all. The values are never in the error.
""".
-spec check(atom(), atom(), [atom(), ...], map()) -> nil | no_return().
check(Class, Selector, Known, Options) ->
    case lists:sort(maps:keys(maps:without([?BT_CLASS_TAG_KEY | Known], Options))) of
        [] -> nil;
        [Key | _] -> refuse(Class, Selector, Known, Key)
    end.

-spec refuse(atom(), atom(), [atom(), ...], term()) -> no_return().
refuse(Class, Selector, Known, Key) ->
    Text = key_text(Key),
    Nearest = nearest(Text, Known),
    Message = beamtalk_error:format_text(
        "Unknown option ~ts for ~ts '~ts': did you mean #~ts?",
        [shown(Key), Class, Selector, Nearest]
    ),
    Names = lists:join(<<", ">>, [<<"#", (atom_to_binary(K))/binary>> || K <- Known]),
    Hint = iolist_to_binary([<<"The options are ">>, Names, <<" (Symbols)">>]),
    Error0 = beamtalk_error:new(argument_error, Class, Selector),
    Error1 = beamtalk_error:with_message(Error0, Message),
    beamtalk_error:raise(beamtalk_error:with_hint(Error1, Hint)).

%% A Symbol is shown as written, a String key in quotes.
shown(Key) when is_atom(Key) -> <<"#", (atom_to_binary(Key))/binary>>;
shown(Key) -> <<"\"", (key_text(Key))/binary, "\"">>.

key_text(Key) when is_atom(Key) -> atom_to_binary(Key);
key_text({beamtalk_string, Bin}) when is_binary(Bin) -> Bin;
key_text(Key) when is_binary(Key) -> Key;
key_text(Key) -> beamtalk_error:term_text(Key).

nearest(Text, Known) ->
    Scored = [{string:jaro_similarity(Text, atom_to_binary(K)), K} || K <- Known],
    {_, Best} = lists:foldl(
        fun
            ({Score, K}, {Top, _}) when Score > Top -> {Score, K};
            (_, Acc) -> Acc
        end,
        hd(Scored),
        tl(Scored)
    ),
    Best.
