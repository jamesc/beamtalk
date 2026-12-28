// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
// BT-7325 measurement, not for merging.
// exp write <std|posix> <dir> <secs>   exp read <file> <a> <b> <secs>
use std::{collections::BTreeMap, env, fs, io, path::Path, time::{Duration, Instant}};

#[cfg(windows)]
fn posix(from: &Path, to: &Path) -> io::Result<()> {
    use std::os::windows::{ffi::OsStrExt, fs::OpenOptionsExt, io::AsRawHandle};
    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn SetFileInformationByHandle(h: *mut core::ffi::c_void, class: i32, p: *const core::ffi::c_void, n: u32) -> i32;
    }
    let f = fs::OpenOptions::new().access_mode(0x0001_0000).open(from)?;
    let to = std::path::absolute(to)?;
    let name: Vec<u16> = to.as_os_str().encode_wide().collect();
    // FILE_RENAME_INFO: u32 flags, pad, HANDLE root, u32 len, u16 name[]
    let mut b: Vec<u64> = vec![0; (20 + name.len() * 2 + 2).div_ceil(8) + 1];
    let size = 20 + name.len() * 2 + 2;
    let p = b.as_mut_ptr().cast::<u8>();
    unsafe {
        p.cast::<u32>().write(1 | 2); // REPLACE_IF_EXISTS | POSIX_SEMANTICS
        p.add(16).cast::<u32>().write((name.len() * 2) as u32);
        core::ptr::copy_nonoverlapping(name.as_ptr(), p.add(20).cast::<u16>(), name.len());
        if SetFileInformationByHandle(f.as_raw_handle(), 22, p.cast(), size as u32) == 0 {
            return Err(io::Error::last_os_error());
        }
    }
    Ok(())
}
#[cfg(not(windows))]
fn posix(from: &Path, to: &Path) -> io::Result<()> { fs::rename(from, to) }

fn main() {
    let a: Vec<String> = env::args().collect();
    let mut seen: BTreeMap<String, u64> = BTreeMap::new();
    let secs = Duration::from_secs(a.last().unwrap().parse().unwrap());
    let start = Instant::now();
    if a[1] == "build" {
        // As `native_beams::publish`: stage in a sibling directory, read the target, rename.
        // `erlc` in place of `write`: a process of its own writes the staged file.
        let dir = Path::new(&a[3]);
        let stage = dir.join("stage");
        let to = dir.join("m.beam");
        let (x, y) = (fs::read(dir.join("a.bin")).unwrap(), fs::read(dir.join("b.bin")).unwrap());
        let mut n = 0u64;
        while start.elapsed() < secs {
            fs::create_dir_all(&stage).unwrap();
            let staged = stage.join("m.beam");
            if a[2] == "erlc" {
                let src = dir.join(if n % 2 == 0 { "a/m.erl" } else { "b/m.erl" });
                let s = std::process::Command::new("erlc").arg("-o").arg(&stage).arg(&src).status().unwrap();
                assert!(s.success());
            } else {
                fs::write(&staged, if n % 2 == 0 { &x } else { &y }).unwrap();
            }
            let new = fs::read(&staged).unwrap();
            let k = match fs::read(&to) { Ok(old) => if old == new { "same" } else { "ok" }.to_string(), Err(e) => format!("own read {e:?}") };
            *seen.entry(k).or_default() += 1;
            if let Err(e) = fs::rename(&staged, &to) { *seen.entry(format!("rename {e:?}")).or_default() += 1; }
            if let Err(e) = fs::remove_dir_all(&stage) { *seen.entry(format!("rmdir {e:?}")).or_default() += 1; }
            n += 1;
        }
        println!("  builder {} {}: {seen:?}", a[2], a[3]);
    } else if a[1] == "write" {
        let dir = Path::new(&a[3]);
        let (x, y) = (fs::read(dir.join("a.bin")).unwrap(), fs::read(dir.join("b.bin")).unwrap());
        let (tmp, to) = (dir.join("m.tmp"), dir.join("m.beam"));
        let mut n = 0u64;
        while start.elapsed() < secs {
            fs::write(&tmp, if n % 2 == 0 { &x } else { &y }).unwrap();
            let r = if a[2] == "std" { fs::rename(&tmp, &to) } else { posix(&tmp, &to) };
            *seen.entry(match r { Ok(()) => "ok".into(), Err(e) => format!("os {:?}", e.raw_os_error()) }).or_default() += 1;
            n += 1;
        }
        println!("  writer {}: {seen:?}", a[2]);
    } else {
        let whole = |b: &[u8]| b.len() > 8 && &b[..4] == b"FOR1" && u32::from_be_bytes(b[4..8].try_into().unwrap()) as usize + 8 == b.len();
        let mut longest = Duration::ZERO;
        let mut gap: Option<Instant> = None;
        while start.elapsed() < secs {
            let k = match fs::read(&a[2]) {
                Ok(b) if whole(&b) => { if let Some(g) = gap.take() { longest = longest.max(g.elapsed()); } "whole".into() }
                Ok(b) => format!("NOT WHOLE, {} bytes", b.len()),
                Err(e) => { gap.get_or_insert_with(Instant::now); format!("{e:?} at {} ms", start.elapsed().as_millis()) }
            };
            *seen.entry(k).or_default() += 1;
        }
        println!("  rust reader {}: {} kinds; {:?}; longest gap {longest:?}", a[2], seen.len(), seen.iter().rev().take(8).collect::<Vec<_>>());
    }
}
