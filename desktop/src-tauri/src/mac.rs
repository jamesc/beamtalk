// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What only the system can do for a window.

use objc2_app_kit::{NSColor, NSWindow};
use objc2_web_kit::WKWebView;
use tauri::WebviewWindow;

/// Give a window without a frame round corners of `radius`, and the shadow of that
/// shape; or, with `None`, what a window with a frame has.
pub fn round(window: &WebviewWindow, radius: Option<f64>) -> tauri::Result<()> {
    let of = window.clone();
    // `AppKit` may be used on the main thread only.
    window.run_on_main_thread(move || {
        let Ok(ns_window) = of.ns_window() else {
            return;
        };
        // SAFETY: Tauri hands out the window's own `NSWindow`, which lives as long as
        // `of` does, and this is the main thread.
        let Some(ns_window) = (unsafe { ns_window.cast::<NSWindow>().as_ref() }) else {
            return;
        };
        let Some(view) = ns_window.contentView() else {
            return;
        };
        view.setWantsLayer(true);
        if let Some(layer) = view.layer() {
            layer.setCornerRadius(radius.unwrap_or(0.0));
            layer.setMasksToBounds(radius.is_some());
        }
        ns_window.setOpaque(radius.is_none());
        let behind = if radius.is_some() {
            NSColor::clearColor()
        } else {
            NSColor::windowBackgroundColor()
        };
        ns_window.setBackgroundColor(Some(&behind));
        ns_window.setHasShadow(true);
        ns_window.invalidateShadow();
    })
}

/// Let a swipe with two fingers go back and forward, as in Safari. Tauri has no setting
/// for it.
pub fn swipe_goes_back(window: &WebviewWindow) -> tauri::Result<()> {
    window.with_webview(|webview| {
        // SAFETY: Tauri hands out the window's own `WKWebView` and calls this on the main
        // thread, where the view lives.
        if let Some(view) = unsafe { webview.inner().cast::<WKWebView>().as_ref() } {
            // SAFETY: as above.
            unsafe { view.setAllowsBackForwardNavigationGestures(true) };
        }
    })
}
