// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Windows process table queries: every running process, a process's
//! executable path and command line, and the TCP ports a process listens on.
//!
//! **DDD Context:** Shared Infrastructure
//!
//! Plain Win32 calls (`CreateToolhelp32Snapshot`, `QueryFullProcessImageNameW`,
//! `GetExtendedTcpTable`), not `wmic` or `PowerShell`. Used by
//! `beamtalk-desktop-broker` (a front's child processes) and `beamtalk
//! release` (the epmd that holds a release directory, BT-5381).

use windows_sys::Win32::Foundation::{CloseHandle, FALSE, INVALID_HANDLE_VALUE};

/// One row of the process table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProcessEntry {
    pub pid: u32,
    /// Recorded at creation, not tracked: the parent may have exited and its
    /// pid been reused.
    pub parent_pid: u32,
    /// The executable's file name, e.g. `epmd.exe`.
    pub exe_name: String,
}

/// Every running process, from a `CreateToolhelp32Snapshot` snapshot. Empty
/// if the snapshot cannot be taken.
#[must_use]
pub fn processes() -> Vec<ProcessEntry> {
    use windows_sys::Win32::System::Diagnostics::ToolHelp::{
        CreateToolhelp32Snapshot, PROCESSENTRY32W, Process32FirstW, Process32NextW,
        TH32CS_SNAPPROCESS,
    };

    // SAFETY: a snapshot of all processes (0 as th32ProcessID, per the API
    // contract); the handle is checked before use and closed below.
    let snapshot = unsafe { CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0) };
    if snapshot == INVALID_HANDLE_VALUE {
        return Vec::new();
    }
    let mut entry = PROCESSENTRY32W {
        // The struct is a few hundred bytes; a 0 here only makes the walk fail.
        dwSize: u32::try_from(std::mem::size_of::<PROCESSENTRY32W>()).unwrap_or(0),
        ..Default::default()
    };
    let mut found = Vec::new();
    // SAFETY: `snapshot` is the live handle above; `entry` is a correctly
    // sized, initialised buffer (`dwSize` set as the API requires).
    if unsafe { Process32FirstW(snapshot, &raw mut entry) } != 0 {
        loop {
            let len = entry
                .szExeFile
                .iter()
                .position(|c| *c == 0)
                .unwrap_or(entry.szExeFile.len());
            found.push(ProcessEntry {
                pid: entry.th32ProcessID,
                parent_pid: entry.th32ParentProcessID,
                exe_name: String::from_utf16_lossy(&entry.szExeFile[..len]),
            });
            // SAFETY: same snapshot and entry, until no entries remain.
            if unsafe { Process32NextW(snapshot, &raw mut entry) } == 0 {
                break;
            }
        }
    }
    // SAFETY: `snapshot` is owned here and not used again.
    unsafe { CloseHandle(snapshot) };
    found
}

/// The full Win32 path of `pid`'s executable, or `None` if the process
/// cannot be opened (gone, or not ours to query).
#[must_use]
pub fn image_path(pid: u32) -> Option<String> {
    use windows_sys::Win32::System::Threading::{
        OpenProcess, PROCESS_NAME_WIN32, PROCESS_QUERY_LIMITED_INFORMATION,
        QueryFullProcessImageNameW,
    };

    // SAFETY: documented parameters; the handle is checked for null and
    // closed below.
    let handle = unsafe { OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid) };
    if handle.is_null() {
        return None;
    }
    // The longest Win32 path, in UTF-16 units.
    let mut size: u32 = 32_768;
    let mut buf = vec![0u16; size as usize];
    // SAFETY: `handle` is valid; `buf` holds `size` u16s, and `size` is
    // updated to the number written.
    let ok = unsafe {
        QueryFullProcessImageNameW(handle, PROCESS_NAME_WIN32, buf.as_mut_ptr(), &raw mut size)
    };
    // SAFETY: `handle` is owned here and not used again.
    unsafe { CloseHandle(handle) };
    if ok == 0 {
        return None;
    }
    let len = usize::try_from(size).unwrap_or(0).min(buf.len());
    Some(String::from_utf16_lossy(&buf[..len]))
}

/// The command line of `pid`, or `None` if the process cannot be opened (gone,
/// or not ours to query).
#[must_use]
pub fn command_line(pid: u32) -> Option<String> {
    use windows_sys::Wdk::System::Threading::{
        NtQueryInformationProcess, ProcessCommandLineInformation,
    };
    use windows_sys::Win32::Foundation::UNICODE_STRING;
    use windows_sys::Win32::System::Threading::{OpenProcess, PROCESS_QUERY_LIMITED_INFORMATION};

    // SAFETY: documented parameters; the handle is checked for null and
    // closed below.
    let handle = unsafe { OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid) };
    if handle.is_null() {
        return None;
    }
    // The header and the longest text it can describe (its length is a u16);
    // u64 elements keep the buffer aligned for the header.
    let mut buf = vec![0u64; (std::mem::size_of::<UNICODE_STRING>() + 0x1_0000).div_ceil(8)];
    let size = u32::try_from(buf.len() * 8).unwrap_or(0);
    // SAFETY: `handle` is valid; `buf` holds `size` writable bytes.
    let status = unsafe {
        NtQueryInformationProcess(
            handle,
            ProcessCommandLineInformation,
            buf.as_mut_ptr().cast(),
            size,
            std::ptr::null_mut(),
        )
    };
    // SAFETY: `handle` is owned here and not used again.
    unsafe { CloseHandle(handle) };
    if status < 0 {
        return None;
    }
    // SAFETY: on success the call wrote a UNICODE_STRING at the start of
    // `buf`, whose `Buffer` points to `Length` bytes of text behind it, in
    // `buf` too, which is alive until the text is copied.
    unsafe {
        let text = buf.as_ptr().cast::<UNICODE_STRING>().read();
        if text.Buffer.is_null() {
            return None;
        }
        let units = std::slice::from_raw_parts(text.Buffer, usize::from(text.Length) / 2);
        Some(String::from_utf16_lossy(units))
    }
}

/// The IPv4 TCP ports `pid` listens on, from `GetExtendedTcpTable`. Empty if
/// the table cannot be read.
#[must_use]
pub fn listening_tcp_ports(pid: u32) -> Vec<u16> {
    use windows_sys::Win32::NetworkManagement::IpHelper::{
        GetExtendedTcpTable, MIB_TCPROW_OWNER_PID, MIB_TCPTABLE_OWNER_PID,
        TCP_TABLE_OWNER_PID_LISTENER,
    };
    use windows_sys::Win32::Networking::WinSock::AF_INET;

    // The table grows between the size query and the read, so retry a few
    // times with the size the last call asked for. u64 elements keep the
    // buffer aligned for the table's u32 fields, and it always holds at least
    // the table header.
    let mut size = std::mem::size_of::<MIB_TCPTABLE_OWNER_PID>();
    let mut buf: Vec<u64> = Vec::new();
    for _ in 0..4 {
        buf.resize(size.div_ceil(8), 0);
        let mut len = u32::try_from(buf.len() * 8).unwrap_or(u32::MAX);
        // SAFETY: `buf` holds `len` writable bytes; on success the API
        // writes a MIB_TCPTABLE_OWNER_PID there, otherwise it sets `len` to
        // the size it needs.
        let rc = unsafe {
            GetExtendedTcpTable(
                buf.as_mut_ptr().cast(),
                &raw mut len,
                FALSE,
                u32::from(AF_INET),
                TCP_TABLE_OWNER_PID_LISTENER,
                0,
            )
        };
        if rc == 0 {
            let table = buf.as_ptr().cast::<MIB_TCPTABLE_OWNER_PID>();
            // SAFETY: the API wrote a MIB_TCPTABLE_OWNER_PID into `buf`: a
            // row count, then that many contiguous rows, all inside `buf`.
            // The rows are reached through a pointer derived from the whole
            // buffer (not a reference to the one-element `table` array), so
            // reading every row stays within its provenance.
            let rows: &[MIB_TCPROW_OWNER_PID] = unsafe {
                let count = std::ptr::addr_of!((*table).dwNumEntries).read() as usize;
                let first = std::ptr::addr_of!((*table).table).cast::<MIB_TCPROW_OWNER_PID>();
                std::slice::from_raw_parts(first, count)
            };
            let mut ports: Vec<u16> = rows
                .iter()
                .filter(|r| r.dwOwningPid == pid)
                // The port is in network byte order in the low 16 bits.
                .map(|r| u16::from_be(u16::try_from(r.dwLocalPort & 0xFFFF).unwrap_or(0)))
                .collect();
            ports.sort_unstable();
            ports.dedup();
            return ports;
        }
        size = (len as usize).max(size);
    }
    Vec::new()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_current_process_is_in_the_table_with_its_image() {
        let me = std::process::id();
        let entry = processes()
            .into_iter()
            .find(|p| p.pid == me)
            .expect("this process is in the snapshot");
        let exe = std::env::current_exe().unwrap();
        assert!(
            entry
                .exe_name
                .eq_ignore_ascii_case(exe.file_name().unwrap().to_str().unwrap()),
            "{entry:?}"
        );
        let image = image_path(me).expect("own image path");
        assert_eq!(
            std::fs::canonicalize(image).unwrap(),
            std::fs::canonicalize(exe).unwrap()
        );
    }

    #[test]
    fn a_listener_of_this_process_is_found() {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        assert!(listening_tcp_ports(std::process::id()).contains(&port));
    }
}
