// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The project's application in its workspace (BT-7373): what a command that
//! opens a project can ask about it, and what it says when it doesn't run.
//!
//! **DDD Context:** Workspace Management
//!
//! A workspace gets only a few variables of the shell that starts it, so that
//! no key gets into it unnoticed. `--env NAME` passes one on. Only names are
//! printed, never a value, and nothing is stored.

use std::path::Path;
use std::time::Duration;

use crate::beam_compiler::escape_erlang_string;
use crate::commands::slow_start::SlowStart;
use crate::commands::util::to_forward_slash;
use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_cli::repl_startup::{ApplicationStart, BeamPaths};
use beamtalk_workspace::application::{Application, ApplicationState};
use miette::{Result, miette};

use super::client::{WorkspaceClient, keep_running_fragment};
use super::startup_command::is_node_boot_var;
use super::storage::workspace_dir;

/// Whether the CLI itself sets the variable `name` for the node: how it boots,
/// where its files are and which epmd it asks. Another value would part them.
/// `beamtalk_workspace_application:is_for_the_node/1` names no such variable as
/// missing; `tests/conformance/workspace_env_conformance.json` holds both to it.
fn is_for_the_node(name: &str) -> bool {
    let upper = name.to_ascii_uppercase();
    is_node_boot_var(upper.as_ref()) || upper == "BEAMTALK_HOME" || upper.starts_with("ERL_")
}

/// The options of every command that opens a project in a workspace.
#[derive(Debug, Clone, Default, PartialEq, Eq, clap::Args)]
pub struct ApplicationArgs {
    /// Pass this environment variable of the shell on to the workspace; may be
    /// given more than once. A workspace gets only a few on its own (`PATH`,
    /// `HOME`, the language, ...), and the value is not stored. If the workspace
    /// runs already and its application doesn't, the application is started
    #[arg(long = "env", value_name = "NAME")]
    pub pass_env: Vec<String>,

    /// Open the project without starting its application. Its code is still built
    /// and loaded, which can run parts of it
    #[arg(long)]
    pub no_application: bool,
}

impl ApplicationArgs {
    /// Fail for a variable that can't be passed on.
    ///
    /// # Errors
    ///
    /// If it isn't a name, isn't set, or decides how the workspace itself starts.
    pub fn check(&self, env: &Env) -> Result<()> {
        for name in &self.pass_env {
            if let Some((name, _)) = name.split_once('=') {
                miette::bail!(
                    "`--env` takes only the name of a variable of this shell: --env {name}"
                );
            }
            let is_name = name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
                && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
            if !is_name {
                miette::bail!("`--env {name}`: that is not the name of an environment variable");
            }
            if is_for_the_node(name) {
                miette::bail!("{name} decides how the workspace itself starts, so it stays out");
            }
            if env.var_os(name).is_none() {
                miette::bail!("{name} is not set in this shell");
            }
        }
        Ok(())
    }

    /// How a new workspace starts the application.
    #[must_use]
    pub fn start(&self) -> ApplicationStart {
        if self.no_application {
            ApplicationStart::No
        } else {
            ApplicationStart::Optional
        }
    }
}

/// What there is to say if a start is asked for while one goes on.
pub(crate) const STILL_STARTING: &str = "The application is still starting, so nothing was \
     changed. Try again in a moment, or end it with: beamtalk workspace stop";

/// The workspace a project was opened in, and what runs there.
pub(crate) struct Opened<'a> {
    pub env: &'a Env,
    pub paths: &'a BeamtalkPaths,
    pub beam_paths: &'a BeamPaths,
    pub project_root: &'a Path,
    pub workspace_id: &'a str,
    pub node_name: &'a str,
    /// The name it was asked for by, if any.
    pub name: Option<&'a str>,
    /// The project's application, if it has one.
    pub app: Option<&'a str>,
}

impl Opened<'_> {
    /// What there is to say about the application once the project is open, a
    /// line each. A workspace that ran before gets the variables of `args` and
    /// starts its application with them, unless that runs.
    ///
    /// # Errors
    ///
    /// If the workspace can't be told about the variables.
    pub(crate) fn lines(&self, args: &ApplicationArgs, is_new: bool) -> Result<Vec<String>> {
        let mut lines = Vec::new();
        let asked = args.no_application || !args.pass_env.is_empty();
        if !is_new && asked {
            let runs = if args.no_application {
                self.application().is_some_and(|a| !a.is_down())
            } else {
                let started = self.start(&args.pass_env)?;
                if started == Started::Now
                    && let Some(app) = self.app
                {
                    lines.push(format!("The application {app} runs now."));
                }
                if started == Started::Starting {
                    lines.push(STILL_STARTING.to_string());
                    return Ok(lines);
                }
                started == Started::Already
            };
            if runs {
                let option = if args.no_application {
                    "--no-application"
                } else {
                    "--env"
                };
                lines.push(format!(
                    "The application {} runs already, so `{option}` changed nothing. `beamtalk \
                     workspace stop` ends it.",
                    self.app.unwrap_or("of the project")
                ));
            } else if args.no_application && !args.pass_env.is_empty() {
                lines.push(
                    "The workspace runs already, so `--env` changed nothing. Leave out \
                     `--no-application` to pass the variable on and start the application."
                        .to_string(),
                );
            }
        }
        lines.extend(self.notice());
        Ok(lines)
    }

    /// Why the application doesn't run and what one can do, a line each; nothing
    /// if it runs, or the project has none.
    pub(crate) fn notice(&self) -> Vec<String> {
        let Some(application) = self.application() else {
            return Vec::new();
        };
        let mut lines = notice(self.env, &application, self.app, self.name);
        if application.has_report
            && let Ok(dir) = workspace_dir(self.paths, self.workspace_id)
        {
            lines.push(format!(
                "The whole report: {}",
                dir.join("startup.log").display()
            ));
        }
        lines
    }

    fn application(&self) -> Option<Application> {
        Application::read(&workspace_dir(self.paths, self.workspace_id).ok()?)
    }

    /// Start the application in the workspace, which gets the variables `names`
    /// first. The values reach it from the environment of the client node, so
    /// they are in no argument list. One that runs already gets none.
    fn start(&self, names: &[String]) -> Result<Started> {
        self.start_after("", names, "")
    }

    /// Start the application with the project's classes as they were built last, for
    /// `beamtalk run .`. The workspace then runs until it is stopped.
    pub(crate) fn start_service(&self) -> Result<Started> {
        let project = escape_erlang_string(&to_forward_slash(&self.project_root.to_string_lossy()));
        self.start_after(
            &format!(
                "Call(beamtalk_workspace_bootstrap, activate_project_modules, \
                 [<<\"{project}\"/utf8>>]), "
            ),
            &[],
            &format!("{}, ", keep_running_fragment(self.node_name)),
        )
    }

    fn start_after(&self, before: &str, names: &[String], once_it_runs: &str) -> Result<Started> {
        let node = self.node_name;
        let app = self.app.unwrap_or("undefined");
        let names = names
            .iter()
            .map(|name| format!("\"{name}\""))
            .collect::<Vec<_>>()
            .join(", ");
        let client = WorkspaceClient {
            env: self.env,
            paths: self.paths,
            beam_paths: self.beam_paths,
            project_root: self.project_root,
            workspace_id: self.workspace_id,
        };
        let eval = format!(
            "Call = fun(M, F, A) -> \
                 case rpc:call('{node}', M, F, A, infinity) of \
                     {{badrpc, Reason}} -> io:format(\"~tp~n\", [Reason]), halt(1); \
                     Value -> Value \
                 end \
             end, \
             Say = fun(Text) -> io:format(\"~ts~n\", [Text]), halt(0) end, \
             case Call(beamtalk_workspace_application, status, []) of \
                 #{{state := running}} -> {once_it_runs}Say(already); \
                 #{{state := starting}} -> Say(starting); \
                 _ -> \
                     {before}\
                     [Call(os, putenv, [Name, os:getenv(Name)]) || Name <- [{names}]], \
                     case '{app}' of \
                         undefined -> \
                             case Call(beamtalk_workspace_application, start, []) of \
                                 #{{state := failed}} -> Say(failed); \
                                 _ -> Say(started) \
                             end; \
                         App -> \
                             case Call(beamtalk_workspace_application, start, [App]) of \
                                 {{failed, _}} -> Say(failed); \
                                 {{How, _}} -> {once_it_runs}Say(How) \
                             end \
                     end \
             end."
        );
        // A supervisor may wait for as long as it likes. The person hears of it.
        let output = std::thread::scope(|scope| {
            let mut slow = SlowStart::new();
            let answer = scope.spawn(|| client.eval(&eval));
            while !answer.is_finished() {
                slow.waiting_for("the application", None);
                std::thread::sleep(Duration::from_millis(50));
            }
            answer
                .join()
                .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
        })?;
        match String::from_utf8_lossy(&output.stdout).trim() {
            "already" if output.status.success() => Ok(Started::Already),
            "started" if output.status.success() => Ok(Started::Now),
            "failed" if output.status.success() => Ok(Started::Failed),
            "starting" if output.status.success() => Ok(Started::Starting),
            said => Err(miette!(
                "Can't start the application in the workspace that runs already.\n\
                 Try stopping the workspace first with: beamtalk workspace stop\n\
                 It said: {said}{}",
                String::from_utf8_lossy(&output.stderr)
            )),
        }
    }
}

/// How the start of an application in a running workspace went.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Started {
    /// It ran before.
    Already,
    /// Somebody else's start isn't over yet, so this one did nothing.
    Starting,
    Now,
    Failed,
}

/// [`Opened::notice`] without the report's file.
fn notice(
    env: &Env,
    application: &Application,
    app: Option<&str>,
    workspace: Option<&str>,
) -> Vec<String> {
    let app = app.map_or_else(String::new, |app| format!(" {app}"));
    let reason = application.reason.as_deref();
    let why = match (application.state, reason) {
        (ApplicationState::Running, _) => return Vec::new(),
        (ApplicationState::Starting, _) => {
            return vec![format!("The application{app} is still starting.")];
        }
        (ApplicationState::Failed, Some(reason)) => format!(": {reason}"),
        (ApplicationState::NotStarted, _) => ", as you asked.".to_string(),
        (ApplicationState::Failed | ApplicationState::Stopped, _) => ".".to_string(),
    };
    let mut lines = vec![format!(
        "The project is open, but its application{app} isn't running{why}"
    )];
    let workspace_option = workspace.map_or_else(String::new, |w| format!(" --workspace {w}"));
    let start_with = |names: &[&str]| {
        format!(
            "beamtalk workspace start{workspace_option} --env {}",
            names.join(" --env ")
        )
    };
    // Set here and not there: the filter is why.
    let here: Vec<&str> = application
        .unset
        .iter()
        .map(String::as_str)
        .filter(|name| !is_for_the_node(name) && env.var_os(name).is_some())
        .collect();
    let missing: Vec<&str> = application
        .missing
        .iter()
        .map(String::as_str)
        .filter(|name| !is_for_the_node(name))
        .collect();
    if !here.is_empty() {
        let (is, them) = if here.len() == 1 {
            ("is", "it")
        } else {
            ("are", "them")
        };
        lines.push(format!(
            "{} {is} set in this shell, but a workspace gets only a few of its variables. To \
             pass {them} on: {}",
            here.join(", "),
            start_with(&here)
        ));
    } else if !missing.is_empty() {
        lines.push(format!(
            "Set {} in this shell, then: {}",
            missing.join(", "),
            start_with(&missing)
        ));
    } else if workspace.is_none() {
        lines.push(if application.state == ApplicationState::Failed {
            "Once that is fixed, start it again: beamtalk run .".to_string()
        } else {
            "To start it: beamtalk run .".to_string()
        });
    }
    lines
}

/// The application in one word or two, for `workspace status`.
pub(crate) fn in_words(application: &Application) -> String {
    let reason = application.reason.as_deref();
    match application.state {
        ApplicationState::Starting => "starting".to_string(),
        ApplicationState::Running => "running".to_string(),
        ApplicationState::Stopped => "not running; it has ended".to_string(),
        ApplicationState::NotStarted => "not started, as asked".to_string(),
        ApplicationState::Failed => format!("not running: {}", reason.unwrap_or("it failed")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn none() -> Env {
        Env::from_pairs::<[(&str, &str); 0], _, _>([])
    }

    fn failed(reason: &str, unset: &[&str], missing: &[&str]) -> Application {
        let names = |names: &[&str]| names.iter().map(ToString::to_string).collect();
        Application {
            state: ApplicationState::Failed,
            reason: Some(reason.to_string()),
            has_report: true,
            unset: names(unset),
            missing: names(missing),
        }
    }

    #[test]
    fn the_reason_is_first() {
        let shop = failed("The shelves are empty", &[], &[]);
        assert_eq!(
            notice(&none(), &shop, Some("shop"), None),
            [
                "The project is open, but its application shop isn't running: The shelves are empty",
                "Once that is fixed, start it again: beamtalk run .",
            ]
        );
    }

    #[test]
    fn a_variable_that_is_set_here_was_not_passed_on() {
        let env = none().with("SHOP_KEY", "s3cret");
        let shop = failed("SHOP_KEY is not set", &["SHOP_KEY"], &["SHOP_KEY"]);
        let lines = notice(&env, &shop, Some("shop"), None);
        assert_eq!(
            lines[1],
            "SHOP_KEY is set in this shell, but a workspace gets only a few of its variables. \
             To pass it on: beamtalk workspace start --env SHOP_KEY"
        );
        assert!(!lines.concat().contains("s3cret"));
    }

    #[test]
    fn a_variable_that_is_set_nowhere_is_to_be_set() {
        let shop = failed("A_B and C_D are not set", &["A_B", "C_D"], &["A_B", "C_D"]);
        assert_eq!(
            notice(&none(), &shop, Some("shop"), Some("front"))[1],
            "Set A_B, C_D in this shell, then: beamtalk workspace start --workspace front \
             --env A_B --env C_D"
        );
    }

    #[test]
    fn what_is_for_the_node_matches_the_conformance_fixture() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/workspace_env_conformance.json");
        let fixture: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        for (key, expected) in [("for_the_node", true), ("of_the_project", false)] {
            let names = fixture[key].as_array().unwrap();
            assert!(!names.is_empty());
            for name in names {
                let name = name.as_str().unwrap();
                assert_eq!(is_for_the_node(name), expected, "{name}");
            }
        }
    }

    #[test]
    fn a_variable_that_would_be_refused_is_not_advised() {
        let shop = failed("ERL_KEY is not set", &["ERL_KEY"], &["ERL_KEY"]);
        let lines = notice(&none(), &shop, Some("shop"), None);
        assert!(!lines.concat().contains("--env"), "{lines:?}");
    }

    #[test]
    fn status_has_the_reason() {
        let mut shop = failed("SHOP_DB is not set", &[], &[]);
        assert_eq!(in_words(&shop), "not running: SHOP_DB is not set");
        shop.state = ApplicationState::Running;
        assert_eq!(in_words(&shop), "running");
    }

    #[test]
    fn one_that_runs_needs_no_words() {
        let mut shop = failed("", &[], &[]);
        shop.state = ApplicationState::Running;
        assert!(notice(&none(), &shop, Some("shop"), None).is_empty());
    }

    #[test]
    fn only_names_of_set_variables_are_passed_on() {
        let env = none()
            .with("SHOP_KEY", "s3cret")
            .with("BEAMTALK_HOME", "elsewhere")
            .with("ERL_FLAGS", "");
        let check = |name: &str| {
            ApplicationArgs {
                pass_env: vec![name.to_string()],
                no_application: false,
            }
            .check(&env)
            .map_err(|error| error.to_string())
        };
        assert_eq!(check("SHOP_KEY"), Ok(()));
        assert_eq!(
            check("SHOP_DB").unwrap_err(),
            "SHOP_DB is not set in this shell"
        );
        assert!(!check("SHOP_KEY=s3cret").unwrap_err().contains("s3cret"));
        assert!(check("ERL_FLAGS").is_err());
        assert!(check("BEAMTALK_HOME").is_err());
        assert!(check("a\"b").is_err());
    }
}
