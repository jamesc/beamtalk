// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Make sure no process a binary started outlives it (BT-5641).
//!
//! A long-lived binary that spawns helper processes from many places (the
//! LSP's `erl` probes and `beamtalk_build_worker` nodes run on blocking
//! threads deep in `beamtalk-core`) cannot rely on each spawn site's `Drop`
//! or `wait()`: exiting with [`std::process::exit`], or on a signal, runs
//! neither, and macOS has no parent-death signal to take the children down.
//! So the binary calls, once:
//!
//! - [`contain`] at startup. On Windows it puts the process in a
//!   kill-on-close Job Object whose handle is never closed by hand, so the
//!   OS kills every descendant when the process ends, however it ends. On
//!   Unix it does nothing.
//! - [`kill_and_reap`] on every exit path, before it exits. On Unix it
//!   freezes the whole descendant tree (`SIGSTOP`, so nothing in it can
//!   spawn more while it is walked), `SIGKILL`s it, and reaps the direct
//!   children. On Windows it does nothing: [`contain`]'s job does it.
//!
//! The process tree comes from `/proc` on Linux and `ps -A -o pid= -o ppid=`
//! elsewhere (macOS and the BSDs).

#[cfg(unix)]
use std::collections::{BTreeSet, HashMap};
use std::time::Duration;

/// Tie every process this one spawns from now on to its lifetime.
///
/// Windows: assign the current process to a kill-on-close Job Object and
/// leak the handle, so the job closes only when the process ends and the
/// OS then terminates every descendant still in it. Unix: a no-op; call
/// [`kill_and_reap`] on each exit path instead.
///
/// # Errors
///
/// Windows: creating the job or assigning the process to it fails.
pub fn contain() -> std::io::Result<()> {
    #[cfg(windows)]
    {
        let job = crate::winjob::JobHandle::new()?;
        job.assign_current()?;
        // Leaked on purpose: closing the handle kills every process in the
        // job, this one included. The OS closes it as the process ends.
        std::mem::forget(job);
    }
    Ok(())
}

/// Kill every descendant of the current process and reap its direct
/// children, waiting at most `reap_within` for them to go.
///
/// Unix: walks the process tree, `SIGSTOP`s each descendant until a walk
/// finds no new one, then `SIGKILL`s them all and reaps the direct children
/// (`waitpid`). A grandchild is reparented to init when its parent dies,
/// and init reaps it. A thread whose child was killed may start another, so
/// after a kill it waits a moment and walks again, until a walk finds
/// nothing or `reap_within` has passed. Windows: a no-op ([`contain`]
/// covers it).
///
/// Closes the [`spawn_gate`](crate::spawn_gate) first, so spawn sites that use
/// it start nothing new once this is called.
///
/// Best effort: a process table that cannot be read leaves the tree alone,
/// and a thread that spawns between the last walk and the process exiting
/// is not seen. Call it only on the way out — it reaps children other code
/// in the process may still hold a `Child` handle for.
pub fn kill_and_reap(reap_within: Duration) {
    // Close first: a spawn site that goes through the gate can no longer add
    // to the tree being walked (BT-5629), on every OS.
    crate::spawn_gate::close();
    #[cfg(unix)]
    unix::kill_and_reap(reap_within);
    #[cfg(not(unix))]
    let _ = reap_within;
}

/// The running process `root` and all its descendants; empty when it has ended.
#[cfg(unix)]
#[must_use]
pub fn process_tree(root: u32) -> BTreeSet<u32> {
    unix::process_table().map_or_else(BTreeSet::new, |table| unix::tree_in(root, &table))
}

/// `SIGKILL` the process `root` and all its descendants, frozen first like in
/// [`kill_and_reap`]. Reaps nothing: `root` need not be this process's child.
#[cfg(unix)]
pub fn kill_tree(root: u32) {
    unix::kill_tree(root);
}

/// Whether the process inherited `signal` as ignored (`SIG_IGN`), as under
/// `nohup` (SIGHUP) or a parent that keeps Ctrl-C from reaching it
/// (SIGINT). A binary that installs its own handler to clean up on a
/// signal should skip one it was started ignoring, or it would start
/// exiting on a signal it was told not to.
#[cfg(unix)]
#[must_use]
pub fn signal_ignored(signal: i32) -> bool {
    // SAFETY: `sigaction` with a null new action only reads the current
    // disposition into `old`, a zeroed (valid) `sigaction` struct.
    unsafe {
        let mut old: libc::sigaction = std::mem::zeroed();
        libc::sigaction(signal, std::ptr::null(), &raw mut old) == 0
            && old.sa_sigaction == libc::SIG_IGN
    }
}

/// The descendants of `root` in a `(pid, ppid)` table, `root` excluded.
#[cfg(unix)]
#[must_use]
pub fn descendants_of(root: u32, table: &[(u32, u32)]) -> BTreeSet<u32> {
    let mut children: HashMap<u32, Vec<u32>> = HashMap::new();
    for &(pid, ppid) in table {
        if pid != ppid {
            children.entry(ppid).or_default().push(pid);
        }
    }
    let mut found = BTreeSet::new();
    let mut stack = vec![root];
    while let Some(parent) = stack.pop() {
        for &child in children.get(&parent).map_or(&[][..], Vec::as_slice) {
            if child != root && found.insert(child) {
                stack.push(child);
            }
        }
    }
    found
}

/// The processes `tree` in the order to kill them: each before its parent in `table`.
///
/// macOS counts what gives a process group its job control, and when an orphan exits
/// whose new parent `launchd` is in the same session (a CI runner, a launch agent), it
/// takes one off for it. At zero it sends SIGHUP to the whole group if a member is
/// stopped, and the group may be that of our caller. A parent killed first makes orphans
/// while others are still stopped (BT-7246).
///
/// This narrows the window, it doesn't close it: the order is that of the signals, not of
/// the exits, and another orphan of our caller's group can exit while the tree is frozen.
/// Under load on a macOS runner, 44 of 600 killed builds hung up their caller before, and
/// none of 600 with this order.
#[cfg(unix)]
fn deepest_first(tree: &BTreeSet<u32>, table: &[(u32, u32)]) -> Vec<u32> {
    let parents: HashMap<u32, u32> = table.iter().copied().collect();
    let depth = |pid: u32| {
        std::iter::successors(Some(pid), |pid| parents.get(pid).copied())
            .skip(1)
            .take(tree.len())
            .take_while(|pid| tree.contains(pid))
            .count()
    };
    let mut order: Vec<u32> = tree.iter().copied().collect();
    order.sort_by_key(|&pid| std::cmp::Reverse(depth(pid)));
    order
}

/// Parse `ps -A -o pid= -o ppid=` output into `(pid, ppid)` pairs, skipping
/// lines that are not two integers.
#[cfg(unix)]
#[must_use]
pub fn parse_ps(output: &str) -> Vec<(u32, u32)> {
    output
        .lines()
        .filter_map(|line| {
            let mut fields = line.split_whitespace();
            let child = fields.next()?.parse().ok()?;
            let parent = fields.next()?.parse().ok()?;
            Some((child, parent))
        })
        .collect()
}

#[cfg(unix)]
mod unix {
    use super::{BTreeSet, deepest_first, descendants_of};
    use std::time::{Duration, Instant};

    /// How many tree walks to make while freezing descendants: one more than
    /// the deepest spawn chain expected (shell → `erlexec` → BEAM →
    /// `erl_child_setup`), with room for a thread that spawns mid-walk.
    const MAX_WALKS: usize = 16;

    /// How long to wait after a kill before walking the tree again. A
    /// thread whose child was just killed sees it exit and may start the
    /// next one (the LSP runs several `erl` probes in a row), so a kill is
    /// only final once a later walk finds nothing new.
    const SETTLE: Duration = Duration::from_millis(100);

    pub(super) fn kill_and_reap(within: Duration) {
        let deadline = Instant::now() + within;
        loop {
            let tree = freeze(descendants_of_self);
            if tree.is_empty() {
                return;
            }
            for &pid in &tree {
                signal(pid, libc::SIGKILL);
            }
            reap(&tree, deadline);
            if Instant::now() >= deadline {
                return;
            }
            // sleep: give a thread whose child was just killed time to start
            // its next one, so the next walk catches it.
            std::thread::sleep(SETTLE.min(deadline - Instant::now()));
        }
    }

    fn descendants_of_self(table: &[(u32, u32)]) -> BTreeSet<u32> {
        descendants_of(std::process::id(), table)
    }

    /// `root`, if it is in the table, and its descendants.
    pub(super) fn tree_in(root: u32, table: &[(u32, u32)]) -> BTreeSet<u32> {
        let mut tree = descendants_of(root, table);
        if table.iter().any(|&(pid, _)| pid == root) {
            tree.insert(root);
        }
        tree
    }

    pub(super) fn kill_tree(root: u32) {
        for pid in freeze(|table| tree_in(root, table)) {
            signal(pid, libc::SIGKILL);
        }
    }

    /// `SIGSTOP` every process of the tree `find` picks from the table, walking the tree again until a walk finds
    /// no new one (a stopped process cannot spawn), and return them all.
    ///
    /// The pids come from a snapshot, so one may have exited and been
    /// reused by an unrelated process before it was stopped. Each walk
    /// therefore also checks what it stopped earlier: a stopped descendant
    /// cannot exit or be reparented (its parent is stopped too, or not in the tree),
    /// so one no longer in the tree was not ours, and is resumed and
    /// dropped. Only pids a later walk confirmed are returned for killing, in the order
    /// to kill them ([`deepest_first`]).
    fn freeze(find: impl Fn(&[(u32, u32)]) -> BTreeSet<u32>) -> Vec<u32> {
        let mut frozen = BTreeSet::new();
        let mut order = Vec::new();
        for walk in 0..=MAX_WALKS {
            let Some(table) = process_table() else { break };
            let tree = find(&table);
            frozen.retain(|pid| {
                let ours = tree.contains(pid);
                if !ours {
                    signal(*pid, libc::SIGCONT);
                }
                ours
            });
            let new: Vec<u32> = tree.difference(&frozen).copied().collect();
            order = deepest_first(&tree, &table);
            if new.is_empty() || walk == MAX_WALKS {
                break;
            }
            for pid in new {
                signal(pid, libc::SIGSTOP);
                frozen.insert(pid);
            }
        }
        order.retain(|pid| frozen.contains(pid));
        order
    }

    fn signal(pid: u32, sig: libc::c_int) {
        if let Ok(pid) = libc::pid_t::try_from(pid) {
            // SAFETY: `kill` takes plain integers; a pid that has gone (or
            // was recycled to a process we may not signal) only makes it
            // return an error, which is ignored.
            unsafe { libc::kill(pid, sig) };
        }
    }

    /// Reap those of `killed` that are our direct children, until all are
    /// reaped or `deadline` passes. Only these pids: a child some other
    /// thread spawned meanwhile is left to the next walk. A pid that is not
    /// our child (a grandchild, or one its spawner already reaped) gives
    /// `ECHILD` and counts as done.
    fn reap(killed: &[u32], deadline: Instant) {
        let mut pending: Vec<libc::pid_t> = killed
            .iter()
            .filter_map(|&pid| libc::pid_t::try_from(pid).ok())
            .collect();
        loop {
            pending.retain(|&pid| {
                let mut status = 0;
                // SAFETY: `waitpid` with a valid out-pointer.
                let got = unsafe { libc::waitpid(pid, &raw mut status, libc::WNOHANG) };
                // `0`: still running; `pid`: reaped; `-1`: not our child.
                got == 0
            });
            if pending.is_empty() || Instant::now() >= deadline {
                return;
            }
            // sleep: polling `waitpid` for the killed children to exit.
            std::thread::sleep(Duration::from_millis(2));
        }
    }

    #[cfg(target_os = "linux")]
    pub(super) fn process_table() -> Option<Vec<(u32, u32)>> {
        let entries = std::fs::read_dir("/proc").ok()?;
        Some(
            entries
                .flatten()
                .filter_map(|entry| {
                    let pid: u32 = entry.file_name().to_str()?.parse().ok()?;
                    let stat = std::fs::read_to_string(entry.path().join("stat")).ok()?;
                    let parent = crate::proc_stat::field(&stat, 4)?.parse().ok()?;
                    Some((pid, parent))
                })
                .collect(),
        )
    }

    #[cfg(not(target_os = "linux"))]
    pub(super) fn process_table() -> Option<Vec<(u32, u32)>> {
        ps_table().map(|(table, _)| table)
    }

    /// The process table from `ps -A -o pid= -o ppid=`, without the `ps`
    /// process itself (it lists itself, as our child, though it has exited
    /// and been reaped by the time the table is walked), plus that `ps`
    /// pid. Used where there is no `/proc`; compiled on every Unix so its
    /// tests run on Linux too.
    #[cfg_attr(target_os = "linux", allow(dead_code, reason = "tests only on Linux"))]
    pub(super) fn ps_table() -> Option<(Vec<(u32, u32)>, u32)> {
        let child = std::process::Command::new("ps")
            .args(["-A", "-o", "pid=", "-o", "ppid="])
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::null())
            .spawn()
            .ok()?;
        let ps_pid = child.id();
        let output = child.wait_with_output().ok()?;
        if !output.status.success() {
            return None;
        }
        let mut table = super::parse_ps(&String::from_utf8_lossy(&output.stdout));
        table.retain(|&(pid, _)| pid != ps_pid);
        Some((table, ps_pid))
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::process::{Command, Stdio};

    #[test]
    fn a_process_is_killed_before_its_parent_bt_7246() {
        // The pids are not in the order of the tree: they wrap around.
        let table = [(1, 0), (50, 1), (60, 50), (20, 60), (70, 50), (90, 1)];
        let tree = BTreeSet::from([20, 50, 60, 70]);
        assert_eq!(deepest_first(&tree, &table), [20, 60, 70, 50]);
        // A process that has gone from the table, and a cycle, still give each pid once.
        assert_eq!(deepest_first(&BTreeSet::from([5]), &table), [5]);
        assert_eq!(
            deepest_first(&BTreeSet::from([5, 6]), &[(5, 6), (6, 5)]).len(),
            2
        );
    }

    #[test]
    fn descendants_of_walks_the_whole_tree_and_only_it() {
        let table = [
            (1, 0),
            (10, 1), // root
            (11, 10),
            (12, 10),
            (13, 11),
            (14, 13),
            (20, 1), // unrelated sibling
            (21, 20),
        ];
        assert_eq!(descendants_of(10, &table), BTreeSet::from([11, 12, 13, 14]));
        assert!(descendants_of(14, &table).is_empty());
    }

    #[test]
    fn descendants_of_survives_a_cycle() {
        // A recycled pid read mid-change can make the table inconsistent.
        let table = [(2, 1), (3, 2), (1, 3)];
        assert_eq!(descendants_of(1, &table), BTreeSet::from([2, 3]));
    }

    #[test]
    fn parse_ps_reads_pid_ppid_pairs() {
        let out = "    1     0\n  412     1\nnot a line\n  999   412  \n\n";
        assert_eq!(parse_ps(out), vec![(1, 0), (412, 1), (999, 412)]);
    }

    /// The `ps` fallback (macOS, the BSDs) must not list the `ps` it ran:
    /// that pid is our child in the table but gone by the walk, and a walk
    /// that kept finding it would never settle.
    #[test]
    fn ps_table_leaves_out_its_own_ps_and_sees_this_process() {
        let (table, ps_pid) = unix::ps_table().expect("run ps");
        assert!(
            table.iter().all(|&(pid, _)| pid != ps_pid),
            "ps {ps_pid} listed itself"
        );
        assert!(
            table.iter().any(|&(pid, _)| pid == std::process::id()),
            "this process is missing from the ps table"
        );
    }

    #[test]
    fn signal_ignored_reports_the_disposition() {
        // SIGURG's default disposition is "ignore" but it is not SIG_IGN.
        assert!(!signal_ignored(libc::SIGURG));
    }

    /// The whole point: a child *and* the grandchild it started are gone
    /// after the call, and the child is reaped. Run in a forked helper so
    /// reaping "every child" cannot steal another test's children.
    #[test]
    fn kill_and_reap_kills_children_and_grandchildren() {
        if std::env::var_os("BT_DESCENDANTS_HELPER").is_some() {
            return;
        }
        let out = Command::new(std::env::current_exe().expect("test binary"))
            .args([
                "--exact",
                "descendants::tests::helper_kill_and_reap",
                "--nocapture",
                "--include-ignored",
            ])
            .env("BT_DESCENDANTS_HELPER", "1")
            .stdin(Stdio::null())
            .output()
            .expect("run helper");
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            out.status.success() && stdout.contains("helper ok"),
            "helper failed: {stdout}\n{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    #[test]
    #[ignore = "run by kill_and_reap_kills_children_and_grandchildren in a child process"]
    fn helper_kill_and_reap() {
        if std::env::var_os("BT_DESCENDANTS_HELPER").is_none() {
            return;
        }
        // `sh` starts a backgrounded `sleep` (the grandchild), prints its
        // pid, then sleeps itself.
        let mut child = Command::new("sh")
            .args(["-c", "sleep 300 & echo $!; exec sleep 300"])
            .stdout(Stdio::piped())
            .spawn()
            .expect("spawn sh");
        let mut line = String::new();
        std::io::BufRead::read_line(
            &mut std::io::BufReader::new(child.stdout.take().expect("stdout")),
            &mut line,
        )
        .expect("read grandchild pid");
        let grandchild: libc::pid_t = line.trim().parse().expect("grandchild pid");
        let child_pid = libc::pid_t::try_from(child.id()).expect("pid");

        kill_and_reap(Duration::from_secs(5));

        assert!(
            !exists(child_pid),
            "child {child_pid} survived (or was not reaped)"
        );
        // Already reaped above, so this returns at once (`ECHILD`).
        let _ = child.wait();
        // The grandchild was reparented to init (or a subreaper) when `sh`
        // died; give that a moment to reap it, then it must be gone.
        let deadline = std::time::Instant::now() + Duration::from_secs(5);
        while exists(grandchild) && !is_zombie(grandchild) {
            assert!(
                std::time::Instant::now() < deadline,
                "grandchild {grandchild} survived"
            );
            // sleep: polling for init to reap the killed grandchild.
            std::thread::sleep(Duration::from_millis(10));
        }
        println!("helper ok");
    }

    /// BT-5629: a thread that starts its next child a while after the last
    /// one died (an `erl` probe chain on a loaded machine) must not slip a
    /// process past `kill_and_reap`. The spawner here waits far longer than
    /// the walk's settle time before each spawn; the gate refuses it.
    #[test]
    fn kill_and_reap_leaves_no_child_a_slow_spawner_starts_later() {
        if std::env::var_os("BT_DESCENDANTS_HELPER").is_some() {
            return;
        }
        let out = Command::new(std::env::current_exe().expect("test binary"))
            .args([
                "--exact",
                "descendants::tests::helper_slow_spawner",
                "--nocapture",
                "--include-ignored",
            ])
            .env("BT_DESCENDANTS_HELPER", "1")
            .stdin(Stdio::null())
            .output()
            .expect("run helper");
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            out.status.success() && stdout.contains("helper ok"),
            "helper failed: {stdout}\n{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    #[test]
    #[ignore = "run by kill_and_reap_leaves_no_child_a_slow_spawner_starts_later in a child process"]
    fn helper_slow_spawner() {
        if std::env::var_os("BT_DESCENDANTS_HELPER").is_none() {
            return;
        }
        let (started_tx, started_rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            loop {
                let mut cmd = Command::new("sleep");
                cmd.arg("300");
                let Ok(mut child) = crate::spawn_gate::spawn(&mut cmd) else {
                    return;
                };
                let _ = started_tx.send(());
                let _ = child.wait();
                // sleep: a spawner thread that is slow to start its next
                // child, longer than the walk's settle time.
                std::thread::sleep(Duration::from_millis(400));
            }
        });
        started_rx.recv().expect("first child started");

        kill_and_reap(Duration::from_secs(5));

        // sleep: let the spawner run its next iteration; it must find the gate closed.
        std::thread::sleep(Duration::from_millis(1200));
        let (table, _) = unix::ps_table().expect("run ps");
        let left = descendants_of(std::process::id(), &table);
        assert!(left.is_empty(), "children outlived kill_and_reap: {left:?}");
        println!("helper ok");
    }

    /// Whether a process (or an unreaped zombie) with `pid` exists.
    fn exists(pid: libc::pid_t) -> bool {
        // SAFETY: probing with signal 0 sends nothing.
        unsafe { libc::kill(pid, 0) == 0 }
    }

    /// Whether `pid` is a zombie (killed, not yet reaped by its new parent).
    fn is_zombie(pid: libc::pid_t) -> bool {
        Command::new("ps")
            .args(["-o", "stat=", "-p", &pid.to_string()])
            .output()
            .is_ok_and(|o| {
                String::from_utf8_lossy(&o.stdout)
                    .trim_start()
                    .starts_with('Z')
            })
    }
}
