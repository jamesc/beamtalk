%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-ifndef(BEAMTALK_MAX_TIMEOUT_HRL).
-define(BEAMTALK_MAX_TIMEOUT_HRL, true).

%% The largest time in milliseconds (about 49 days) that `receive ... after`,
%% `erlang:send_after/3` and `gen_server:call/3` accept.
-define(MAX_TIMEOUT_MS, 16#FFFFFFFF).

-endif.
