// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What only `AppKit` can do for the list's window.

use objc2_app_kit::{NSColor, NSWindow};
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
