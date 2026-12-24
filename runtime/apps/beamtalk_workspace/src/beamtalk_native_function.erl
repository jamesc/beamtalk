%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_native_function).

%%% **DDD Context:** Workspace Context

-moduledoc """
Where the Erlang code behind a `self delegate` method (ADR 0056, ADR 0101) is in
the text of its backing module.

A `native:` actor's method is a message to the backing gen_server, so its code is
the clause that takes that message (`clause/2`). Any other `native:` class calls a
function named by the selector (`function/3`).

The text is read with `erl_scan`, not matched line by line, so a head over several
lines, a comment or a string that looks like code cannot mislead it. It is not
parsed: a file uses macros that only its own includes define.

A file is UTF-8, or Latin-1 when its first lines say so. Everything outside the file
is UTF-8: `read_text/1` and `file_bytes/1` are the way in and out.
""".

-export([clause/2, function/3, read_text/1, file_bytes/1]).

-export_type([place/0]).

-type place() :: #{
    name := binary(), arity := arity(), line := pos_integer(), end_line := pos_integer()
}.

-doc """
The bytes of an Erlang file as UTF-8 text. Bytes that are not in the encoding that the
file has are read as Latin-1, so that they can be shown.
""".
-spec read_text(binary()) -> binary().
read_text(Bytes) ->
    case
        epp:read_encoding_from_binary(Bytes) =/= latin1 andalso unicode:characters_to_binary(Bytes)
    of
        Text when is_binary(Text) -> Text;
        _ -> unicode:characters_to_binary(Bytes, latin1)
    end.

-doc """
UTF-8 `Text` as the bytes of an Erlang file, in the encoding that its first lines name.
`error` when that is Latin-1 and the text has a character that Latin-1 does not have.
""".
-spec file_bytes(binary()) -> {ok, binary()} | error.
file_bytes(Text) ->
    case epp:read_encoding_from_binary(Text) of
        latin1 ->
            case unicode:characters_to_binary(Text, utf8, latin1) of
                Bytes when is_binary(Bytes) -> {ok, Bytes};
                _ -> error
            end;
        _ ->
            {ok, Text}
    end.

-doc "The function `Name/Arity` in `Text`, all its clauses.".
-spec function(binary(), binary(), arity()) -> place() | none.
function(Text, Name, Arity) ->
    first([
        place(Fun, Form)
     || {Fun, Form} <- functions(Text), atom_to_binary(Fun) =:= Name, arity(Form) =:= Arity
    ]).

-doc """
The clause in `Text` that takes the message `{Selector, Args}`: one of `handle_call`
itself, or else of a function it hands its calls on to.
""".
-spec clause(binary(), binary()) -> place() | none.
clause(Text, Selector) ->
    Found = [
        {Fun, Clause}
     || {Fun, Form} <- functions(Text), Clause <- clauses(Fun, Form), takes(Selector, Fun, Clause)
    ],
    {Direct, Others} = lists:partition(fun({Fun, _}) -> Fun =:= handle_call end, Found),
    first([place(Fun, Clause) || {Fun, Clause} <- Direct ++ Others]).

first([Place | _]) -> Place;
first([]) -> none.

%% `{'writeLine:', [Data]}`. Outside `handle_call` the arguments have to be a list
%% in the head: `handle_info({close, Port})` is another message with that name.
takes(Selector, _Fun, [_, {'(', _}, {'{', _}, {atom, _, Name}, {',', _}, {'[', _} | _]) ->
    atom_to_binary(Name) =:= Selector;
takes(Selector, handle_call, [_, {'(', _}, {'{', _}, {atom, _, Name}, {',', _} | _]) ->
    atom_to_binary(Name) =:= Selector;
takes(_Selector, _Fun, _Clause) ->
    false.

place(Fun, Tokens) ->
    #{
        name => atom_to_binary(Fun),
        arity => arity(Tokens),
        line => erl_scan:line(hd(Tokens)),
        end_line => erl_scan:line(lists:last(Tokens))
    }.

%% The functions of a file, each with its tokens up to and with the full stop.
%% The atoms of a loaded module's own source are all that this can intern.
functions(Text) ->
    case unicode:characters_to_list(Text) of
        Chars when is_list(Chars) ->
            case erl_scan:string(Chars) of
                {ok, Tokens, _} ->
                    [{Fun, Form} || [{atom, _, Fun}, {'(', _} | _] = Form <- forms(Tokens)];
                {error, _, _} ->
                    []
            end;
        _NotUtf8 ->
            []
    end.

forms([]) ->
    [];
forms(Tokens) ->
    case lists:splitwith(fun(Token) -> element(1, Token) =/= dot end, Tokens) of
        {Form, [Dot | Rest]} -> [Form ++ [Dot] | forms(Rest)];
        {_Unfinished, []} -> []
    end.

%% A clause ends where `; Fun(` begins the next one: inside a body, what follows a
%% `;` is a pattern or a guard, and neither can call the function.
clauses(Fun, Form) -> clauses(Fun, Form, []).

clauses(Fun, [{';', _} = End, {atom, _, Fun} = Head, {'(', _} = Open | Rest], Clause) ->
    [lists:reverse(Clause, [End]) | clauses(Fun, Rest, [Open, Head])];
clauses(Fun, [Token | Rest], Clause) ->
    clauses(Fun, Rest, [Token | Clause]);
clauses(_Fun, [], Clause) ->
    [lists:reverse(Clause)].

arity([_Fun, {'(', _}, {')', _} | _]) -> 0;
arity([_Fun, {'(', _} | Rest]) -> arity(Rest, 0, 1).

arity([{',', _} | Rest], 0, N) ->
    arity(Rest, 0, N + 1);
arity([{')', _} | _], 0, N) ->
    N;
arity([Token | Rest], Depth, N) ->
    case element(1, Token) of
        Open when Open =:= '('; Open =:= '['; Open =:= '{'; Open =:= '<<' ->
            arity(Rest, Depth + 1, N);
        Close when Close =:= ')'; Close =:= ']'; Close =:= '}'; Close =:= '>>' ->
            arity(Rest, Depth - 1, N);
        _ ->
            arity(Rest, Depth, N)
    end;
arity([], _Depth, N) ->
    N.
