// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The largest request a client may send a workspace (BT-5780).
//!
//! Once a connection is authenticated, the workspace accepts WebSocket frames
//! up to [`MAX_REQUEST_FRAME_BYTES`] (`?WS_MAX_FRAME_BYTES` in
//! `runtime/apps/beamtalk_runtime/include/beamtalk.hrl`, which
//! `beamtalk_ws_handler` hands to cowboy as `max_frame_size`). A bigger frame
//! is refused with close code [`CLOSE_MESSAGE_TOO_BIG`] and the connection is
//! dropped, so clients check a request with [`check_request_size`] before
//! sending it, and report a 1009 close with [`request_too_large_message`].
//! The header is canonical: `max_request_frame_bytes_matches_erlang_macro`
//! reads it and fails if this constant drifts.

/// The largest request frame, in bytes, an authenticated client may send.
pub const MAX_REQUEST_FRAME_BYTES: usize = 1_048_576;

/// RFC 6455 close code 1009 ("message too big"): the workspace refused a
/// frame over [`MAX_REQUEST_FRAME_BYTES`].
pub const CLOSE_MESSAGE_TOO_BIG: u16 = 1009;

/// Whether a close with `code` (`None`: a close frame without one) is the
/// workspace refusing a frame over [`MAX_REQUEST_FRAME_BYTES`].
#[must_use]
pub fn is_message_too_big(code: Option<u16>) -> bool {
    code == Some(CLOSE_MESSAGE_TOO_BIG)
}

/// The error for a request over [`MAX_REQUEST_FRAME_BYTES`]: what was too
/// large, the limit, and what to do instead. `size` is the request's size in
/// bytes when known (a 1009 close from the workspace does not say).
#[must_use]
pub fn request_too_large_message(size: Option<usize>) -> String {
    let what = match size {
        Some(size) => format!("Request too large: {size} bytes"),
        None => "Request too large".to_string(),
    };
    format!(
        "{what}; the workspace accepts at most {MAX_REQUEST_FRAME_BYTES} bytes ({} KiB) per \
         request. Nothing was run. Split the code into smaller requests, or put it in a \
         source file and load that instead.",
        MAX_REQUEST_FRAME_BYTES / 1024
    )
}

/// Refuse a serialized request over [`MAX_REQUEST_FRAME_BYTES`] before it is
/// sent: the workspace would otherwise drop the connection with no reply.
///
/// # Errors
/// [`request_too_large_message`] for a request over the limit.
pub fn check_request_size(request: &str) -> Result<(), String> {
    if request.len() > MAX_REQUEST_FRAME_BYTES {
        Err(request_too_large_message(Some(request.len())))
    } else {
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn max_request_frame_bytes_matches_erlang_macro() {
        // `?WS_MAX_FRAME_BYTES` in beamtalk.hrl is the canonical value (the
        // cap the workspace hands cowboy); read it so changing one side fails.
        let hrl_path = beamtalk_workspace::cargo_workspace_root!()
            .join("runtime/apps/beamtalk_runtime/include/beamtalk.hrl");
        let hrl = std::fs::read_to_string(&hrl_path)
            .unwrap_or_else(|e| panic!("read {}: {e}", hrl_path.display()));
        let erlang_value: usize = hrl
            .lines()
            .find_map(|line| {
                line.trim()
                    .strip_prefix("-define(WS_MAX_FRAME_BYTES, ")?
                    .strip_suffix(").")
            })
            .expect("beamtalk.hrl defines ?WS_MAX_FRAME_BYTES")
            .parse()
            .expect("?WS_MAX_FRAME_BYTES is an integer literal");
        assert_eq!(MAX_REQUEST_FRAME_BYTES, erlang_value);
    }

    #[test]
    fn a_request_at_the_limit_is_accepted() {
        assert!(check_request_size(&"x".repeat(MAX_REQUEST_FRAME_BYTES)).is_ok());
    }

    #[test]
    fn a_request_over_the_limit_is_refused_with_the_limit() {
        let err = check_request_size(&"x".repeat(MAX_REQUEST_FRAME_BYTES + 1)).unwrap_err();
        assert!(err.contains("too large"), "{err}");
        assert!(
            err.contains(&(MAX_REQUEST_FRAME_BYTES + 1).to_string()),
            "{err}"
        );
        assert!(err.contains(&MAX_REQUEST_FRAME_BYTES.to_string()), "{err}");
        assert!(err.contains("(1024 KiB)"), "{err}");
    }

    #[test]
    fn only_close_code_1009_is_too_big() {
        assert!(is_message_too_big(Some(1009)));
        assert!(!is_message_too_big(Some(1000)));
        assert!(!is_message_too_big(None));
    }
}
