%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_web).

%%% **DDD Context:** Workspace Context

-moduledoc """
The web page where a branch becomes a pull request (BT-7484), worked out from a
remote's address and from what the remote's server printed on a push.

Nothing is asked over the network and no token is used: the page opens in the
person's browser, with the sign-in they have there. A sign-in inside the remote's
address (`https://name:token@host/...`) is left out of every link.

A server can print anything, so of its links only one on the remote's own host is
taken, and only with `https` (or the scheme the remote itself uses).
""".

-export([new_pull_request/3, new_pull_request/5]).
-export([printed_link/2, is_open_request/1, without_sign_in/2]).

-type place() :: #{
    scheme := binary(), host := binary(), port := inet:port_number() | undefined, path := binary()
}.

-define(MAX_LINK_BYTES, 2000).
%% Servers refuse an address that is much longer, GitHub from about 8000 bytes on.
-define(MAX_FILLED_BYTES, 6000).

-doc """
The page that opens a pull request for `Branch`, or shows the open one: GitHub's
comparison with `Main`, or GitLab's form for a merge request. `nil` for another
host, and when `Main` is not known on GitHub or is the branch itself.
""".
-spec new_pull_request(binary(), binary(), binary() | nil) -> binary() | nil.
new_pull_request(_Address, Branch, Branch) ->
    nil;
new_pull_request(Address, Branch, Main) ->
    case place(Address) of
        #{host := Host} = Place -> page(kind(Host), Place, Branch, Main);
        nil -> nil
    end.

-doc """
The same page with the title and the text of the pull request filled in. A text for which the
link would get too long is left out, and `text_left_out` is true then.
""".
-spec new_pull_request(binary(), binary(), binary() | nil, binary() | nil, binary() | nil) ->
    #{page := binary(), text_left_out := boolean()} | nil.
new_pull_request(Address, Branch, Main, Title, Text) ->
    case {place(Address), new_pull_request(Address, Branch, Main)} of
        {#{host := Host}, Page} when is_binary(Page) ->
            {TitleKey, TextKey} = keys(kind(Host)),
            Titled = <<Page/binary, (filled(TitleKey, Title))/binary>>,
            Whole = <<Titled/binary, (filled(TextKey, Text))/binary>>,
            case byte_size(Whole) =< ?MAX_FILLED_BYTES of
                true -> #{page => Whole, text_left_out => false};
                false -> #{page => Titled, text_left_out => true}
            end;
        _ ->
            nil
    end.

%% Only these have a page to fill in.
-spec keys(github | gitlab) -> {binary(), binary()}.
keys(github) -> {<<"title">>, <<"body">>};
keys(gitlab) -> {<<"merge_request%5Btitle%5D">>, <<"merge_request%5Bdescription%5D">>}.

-spec filled(binary(), binary() | nil) -> binary().
filled(_Key, nil) -> <<>>;
filled(Key, Value) -> <<"&", Key/binary, "=", (quoted(Value))/binary>>.

-spec page(github | gitlab | other, place(), binary(), binary() | nil) -> binary() | nil.
page(github, #{path := Path} = Place, Branch, Main) when is_binary(Main) ->
    case binary:split(Path, <<"/">>, [global]) of
        [Owner, Repository] when Owner =/= <<>>, Repository =/= <<>> ->
            <<
                (site(Place))/binary,
                "/",
                (quoted(Path))/binary,
                "/compare/",
                (quoted(Main))/binary,
                "...",
                (quoted(Branch))/binary,
                "?expand=1"
            >>;
        _ ->
            nil
    end;
page(gitlab, #{path := Path} = Place, Branch, _Main) ->
    <<
        (site(Place))/binary,
        "/",
        (quoted(Path))/binary,
        "/-/merge_requests/new?merge_request%5Bsource_branch%5D=",
        (quoted(Branch))/binary
    >>;
page(_Kind, _Place, _Branch, _Main) ->
    nil.

-doc """
The first link to a pull request, or to the page for a new one, that the server of
the remote at `Address` printed in `Output`, or `nil`.
""".
-spec printed_link(binary(), binary()) -> binary() | nil.
printed_link(Address, Output) ->
    case place(Address) of
        nil ->
            nil;
        Place ->
            %% What a server prints is on lines that git begins with `remote:`.
            Found = [
                Link
             || <<"remote:", Line/binary>> <- binary:split(Output, [<<"\n">>, <<"\r">>], [global]),
                Link <- binary:split(Line, [<<" ">>, <<"\t">>], [global, trim_all]),
                is_page_of(Place, Link)
            ],
            case Found of
                [First | _] -> First;
                [] -> nil
            end
    end.

-doc "Whether a link of `printed_link/2` is a pull request that exists, by its number.".
-spec is_open_request(binary()) -> boolean().
is_open_request(Link) ->
    %% Only the first of these words counts: a branch can have the name `pull/7`.
    First = <<"^(?>[^?#]*?/(?:merge_requests|pull|pulls|pull-requests)/)[0-9]+(?:[/?#]|$)">>,
    re:run(Link, First, [{capture, none}]) =:= match.

-spec is_page_of(place(), binary()) -> boolean().
is_page_of(#{scheme := Scheme, host := Host, port := Port, path := Path}, Link) ->
    maybe
        true ?= byte_size(Link) =< ?MAX_LINK_BYTES,
        #{scheme := Scheme, host := LinkHost, path := LinkPath} = Uri ?= parsed(Link),
        false ?= maps:is_key(userinfo, Uri),
        true ?= string:lowercase(LinkHost) =:= Host,
        true ?= maps:get(port, Uri, undefined) =:= Port,
        Rest = string:prefix(LinkPath, <<"/", (quoted(Path))/binary, "/">>),
        true ?= is_binary(Rest),
        %% A browser would follow `..` out of the repository.
        nomatch ?= re:run(LinkPath, <<"(^|/)(\\.|%2e){1,2}(/|$)">>, [caseless]),
        re:run(Rest, <<"^(-/merge_requests|merge_requests|pull|pulls|pull-requests|compare)/">>, [
            {capture, none}
        ]) =:= match
    else
        _ -> false
    end.

-doc """
`Text` with the sign-in taken out of every address in it (`https://name:token@host`
becomes `https://host`), and with nothing of the sign-ins in `Addresses`, which are the
project's own remotes: a password there can hold a `/` or a quote, and a hook that gets
the address can print any part of it.
""".
-spec without_sign_in(binary(), [binary()]) -> binary().
without_sign_in(Text0, Addresses) ->
    Secrets = lists:usort(lists:append([secrets(Address) || Address <- Addresses])),
    %% The longest first, since one can be a part of another.
    Text = lists:foldl(
        fun(Secret, Acc) -> binary:replace(Acc, Secret, <<"***">>, [global]) end,
        Text0,
        lists:sort(fun(A, B) -> byte_size(A) >= byte_size(B) end, Secrets)
    ),
    re:replace(Text, <<"(://)[^/\\s]*@">>, <<"\\1">>, [global, {return, binary}]).

%% What must not be shown of an address: the sign-in before the `@`, its parts, and what
%% stands after a `?`; each as it is written and as it reads decoded. A part counts from
%% four characters on: a shorter one stands in ordinary words, and stars there would tell it.
-spec secrets(binary()) -> [binary()].
secrets(Address) ->
    case binary:split(Address, <<"://">>) of
        [_Scheme, Rest] ->
            Query = tl(binary:split(Rest, <<"?">>)),
            {Whole, Parts} =
                case re:run(Rest, <<"^(.*)@">>, [dotall, {capture, all_but_first, binary}]) of
                    {match, [SignIn]} -> sign_in(SignIn);
                    nomatch -> {[], []}
                end,
            Long = [Part || Part <- both(Query ++ Parts), byte_size(Part) >= 4],
            [Secret || Secret <- both(Whole) ++ Long, Secret =/= <<>>];
        [_] ->
            []
    end.

-spec sign_in(binary()) -> {[binary()], [binary()]}.
sign_in(SignIn) ->
    case binary:split(SignIn, <<":">>) of
        %% The name in `ssh://git@host`.
        [<<"git">>] ->
            {[], []};
        [Name] ->
            {[], [Name]};
        %% Some servers take the token as the name, with a password that says nothing.
        [Name, Password] when
            Password =:= <<>>;
            Password =:= <<"x">>;
            Password =:= <<"x-oauth-basic">>;
            byte_size(Name) >= 20
        ->
            {[SignIn], [Name, Password]};
        [_Name, Password] ->
            {[SignIn], [Password]}
    end.

-spec both([binary()]) -> [binary()].
both(Texts) ->
    Texts ++ [decoded(Text) || Text <- Texts].

%% What the browser needs of a remote's address, in each of the forms git takes:
%% `https://host/path`, `ssh://git@host/path` and `git@host:path`. `nil` for a path on
%% this machine and for anything else.
-spec place(binary()) -> place() | nil.
place(Address) ->
    %% A path on a server can be bytes that are no text. There is no link then.
    case unicode:characters_to_binary(Address) of
        Address -> text_place(Address);
        _ -> nil
    end.

-spec text_place(binary()) -> place() | nil.
text_place(Address) ->
    case parsed(Address) of
        #{scheme := Scheme0, host := Host, path := <<"/", Path0/binary>>} = Uri ->
            Path = decoded(Path0),
            case string:lowercase(Scheme0) of
                Scheme when Scheme =:= <<"https">>; Scheme =:= <<"http">> ->
                    made(Scheme, Host, maps:get(port, Uri, undefined), Path);
                %% The port is the one of ssh, not of the web server.
                Ssh when Ssh =:= <<"ssh">>; Ssh =:= <<"git+ssh">>; Ssh =:= <<"ssh+git">> ->
                    made(<<"https">>, Host, undefined, Path);
                _ ->
                    nil
            end;
        _ ->
            scp_like(Address)
    end.

%% A path as it is written in an address, without its `%XX`; empty when that is no text.
-spec decoded(binary()) -> binary().
decoded(Path) ->
    try uri_string:percent_decode(Path) of
        Text when is_binary(Text) -> Text;
        _ -> <<>>
    catch
        %% It throws at a wrong `%`, and crashes on bytes that are no text.
        _:_ -> <<>>
    end.

%% `uri_string:parse/1` takes only bytes that an address can have, and crashes on others.
-spec parsed(binary()) -> uri_string:uri_map() | {error, term()}.
parsed(Text) ->
    case lists:all(fun(Byte) -> Byte > 32 andalso Byte < 127 end, binary_to_list(Text)) of
        true ->
            case uri_string:parse(Text) of
                Uri when is_map(Uri) -> Uri;
                _ -> {error, invalid_uri}
            end;
        false ->
            {error, invalid_uri}
    end.

%% `[user@]host:path`. A single letter before the colon is a drive on Windows.
-spec scp_like(binary()) -> place() | nil.
scp_like(Address) ->
    case
        re:run(Address, <<"^(?:[^@/:\\s]+@)?([A-Za-z0-9][A-Za-z0-9.-]+):/?([^/:\\s][^\\s]*)$">>, [
            {capture, all_but_first, binary}
        ])
    of
        {match, [Host, Path]} -> made(<<"https">>, Host, undefined, Path);
        nomatch -> nil
    end.

-spec made(binary(), binary(), inet:port_number() | undefined, binary()) -> place() | nil.
made(Scheme, Host0, Port, Path0) ->
    Path = without_ending(string:trim(Path0, both, "/")),
    Host = string:lowercase(Host0),
    case
        Path =/= <<>> andalso
            re:run(Host, <<"^[a-z0-9]([a-z0-9.-]*[a-z0-9])?$">>, [{capture, none}]) =:= match
    of
        true -> #{scheme => Scheme, host => web_host(Host), port => Port, path => Path};
        false -> nil
    end.

%% The hosts that take ssh on the port of https have a name of their own.
-spec web_host(binary()) -> binary().
web_host(<<"ssh.github.com">>) ->
    <<"github.com">>;
web_host(<<"altssh.gitlab.com">>) ->
    <<"gitlab.com">>;
web_host(Host) ->
    %% `github.com-work` is a name from `~/.ssh/config`, for a second account.
    case re:run(Host, <<"^(git(?:hub|lab)\\.com)-[^.]+$">>, [{capture, all_but_first, binary}]) of
        {match, [Real]} -> Real;
        nomatch -> Host
    end.

-spec without_ending(binary()) -> binary().
without_ending(Path) ->
    Size = byte_size(Path) - 4,
    case Path of
        <<Name:Size/binary, ".git">> when Size > 0 -> Name;
        _ -> Path
    end.

%% A company's own server is known by its name: `github.example.com`.
-spec kind(binary()) -> github | gitlab | other.
kind(<<"github.", _/binary>>) -> github;
kind(<<"gitlab.", _/binary>>) -> gitlab;
kind(_Host) -> other.

-spec site(place()) -> binary().
site(#{scheme := Scheme, host := Host, port := undefined}) ->
    <<Scheme/binary, "://", Host/binary>>;
site(#{scheme := Scheme, host := Host, port := Port}) ->
    <<Scheme/binary, "://", Host/binary, ":", (integer_to_binary(Port))/binary>>.

%% Every byte that could mean something in an address is written as `%XX`, except `/`.
%% Byte by byte, since a branch's name need not be UTF-8.
-spec quoted(binary()) -> binary().
quoted(Text) ->
    <<<<(quoted_byte(Byte))/binary>> || <<Byte>> <= Text>>.

-spec quoted_byte(byte()) -> binary().
quoted_byte(Byte) when
    Byte >= $a, Byte =< $z;
    Byte >= $A, Byte =< $Z;
    Byte >= $0, Byte =< $9;
    Byte =:= $/;
    Byte =:= $-;
    Byte =:= $.;
    Byte =:= $_;
    Byte =:= $~
->
    <<Byte>>;
quoted_byte(Byte) ->
    <<"%", (binary:encode_hex(<<Byte>>))/binary>>.
