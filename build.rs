//! Build script is required to inject the commit hash into the binary.
//! This is used for checking for updates when doing `uiua update main`.

use std::{env, fs, path::Path, process::Command};

fn main() {
    println!("cargo::rerun-if-changed=build.rs");
    if env::var_os("CARGO_FEATURE_BINARY").is_none()
        || env::var_os("CARGO_FEATURE_NO_SELF_UPDATE").is_some()
    {
        return;
    }
    let commit = if Path::new(".git").is_dir() {
        println!("cargo::rerun-if-changed=.git/HEAD");
        let mut commit = git(&["rev-parse", "HEAD"]);
        if let Ok(head) = fs::read_to_string(".git/HEAD")
            && let Some(branch) = head.trim().strip_prefix("ref: ")
        {
            let path = Path::new(".git").join(branch);
            let path = if path.is_file() {
                path
            } else {
                ".git/logs/HEAD".into()
            };
            if path.is_file() {
                println!("cargo::rerun-if-changed={}", path.display());
            } else {
                // Avoid embedding a stale commit if no per-HEAD change exists
                commit = None;
            }
        }
        commit
    } else {
        // If no .git, probably originally from `cargo install uiua`
        // Cargo includes the source commit in published crate archives
        println!("cargo::rerun-if-changed=.cargo_vcs_info.json");
        (fs::read_to_string(".cargo_vcs_info.json").ok())
            .and_then(|s| serde_json::from_str::<serde_json::Value>(&s).ok())
            .and_then(|v| v["git"]["sha1"].as_str().map(str::to_owned))
    };
    if let Some(commit) = commit {
        println!("cargo::rustc-env=UIUA_GIT_COMMIT={commit}");
    }
}

fn git(args: &[&str]) -> Option<String> {
    let output = Command::new("git").args(args).output().ok()?;
    (output.status.success()).then(|| String::from_utf8_lossy(&output.stdout).trim().to_owned())
}
