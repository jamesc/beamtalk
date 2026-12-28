%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_source_chunk).

%%% **DDD Context:** Compilation (Anti-Corruption Layer)

-moduledoc """
The source a class was compiled from, in a chunk of its `.beam` (BT-5166).

`beamtalk build` puts it there (`beamtalk_build_worker`), and a workspace reads it when
somebody changes a class that it has no source of: one of a dependency, or one in a
release. The chunk is not part of what `beam_lib:md5/1` covers, and the VM drops it when
it loads the module.
""".

-export([add/2, read/1]).

%% As in `beam_compiler/source_chunk.rs`, which takes it out for a release.
-define(CHUNK, "BtSr").

-doc "`Beam` with `Source`, UTF-8 text, as its source chunk.".
-spec add(binary(), binary()) -> binary().
add(Beam, Source) ->
    {ok, _Module, Chunks} = beam_lib:all_chunks(Beam),
    {ok, WithSource} = beam_lib:build_module(
        lists:keydelete(?CHUNK, 1, Chunks) ++ [{?CHUNK, zlib:compress(Source)}]
    ),
    WithSource.

-doc "The source in `Beam`, or `error` if the build put none there.".
-spec read(binary()) -> {ok, binary()} | error.
read(Beam) ->
    case beam_lib:chunks(Beam, [?CHUNK], [allow_missing_chunks]) of
        {ok, {_Module, [{?CHUNK, Compressed}]}} when is_binary(Compressed) ->
            {ok, zlib:uncompress(Compressed)};
        _ ->
            error
    end.
