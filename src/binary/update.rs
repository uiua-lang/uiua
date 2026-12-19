use std::{
    cmp::Ordering,
    env,
    error::Error,
    fs,
    io::{self, Write, stdout},
    path::Path,
    process::Command,
    sync::mpsc,
    thread,
    time::Duration,
};

use clap::Subcommand;
use colored::Colorize;
use rand::seq::SliceRandom;
use semver::Version;
use serde::Deserialize;
use uiua::Primitive;

const RELEASES_URL: &str = "https://api.github.com/repos/uiua-lang/uiua/releases";
const COMMIT_HASH: Option<&str> = match option_env!("UIUA_GIT_COMMIT") {
    Some(hash) if !hash.is_empty() => Some(hash),
    _ => None,
};

#[derive(Subcommand)]
pub enum UpdateCommand {
    #[clap(about = "Download the latest release, including pre-releases")]
    Pre,
    #[clap(about = "Download the latest main branch binary")]
    Main,
}

#[derive(Deserialize)]
struct Release {
    tag_name: String,
    draft: bool,
    assets: Vec<Asset>,
}

#[derive(Deserialize)]
struct Asset {
    name: String,
    browser_download_url: String,
}

#[derive(Deserialize)]
struct Commit {
    sha: String,
}

enum UpdateStatus {
    Current,
    Available,
    LocalNewer,
    Diverged,
}

fn get(url: &str) -> Result<ureq::http::Response<ureq::Body>, ureq::Error> {
    ureq::get(url)
        .header("User-Agent", concat!("Uiua/", env!("CARGO_PKG_VERSION")))
        .call()
}

pub fn update(
    command: Option<UpdateCommand>,
    check: bool,
    no_color: bool,
) -> Result<(), Box<dyn Error>> {
    if no_color {
        colored::control::set_override(false);
    }
    let main = matches!(command, Some(UpdateCommand::Main));
    // Find release
    let release = match command {
        Some(UpdateCommand::Main) => serde_json::from_reader(
            get(&format!("{RELEASES_URL}/tags/latest"))?
                .body_mut()
                .as_reader(),
        )?,
        Some(UpdateCommand::Pre) => serde_json::from_reader::<_, Vec<Release>>(
            get(&format!("{RELEASES_URL}?per_page=10&page=1"))?
                .body_mut()
                .as_reader(),
        )?
        .into_iter()
        .find(|r| !r.draft && r.tag_name != "latest")
        .ok_or("No release found")?,
        _ => serde_json::from_reader(
            get(&format!("{RELEASES_URL}/latest"))?
                .body_mut()
                .as_reader(),
        )?,
    };
    let update_command = match command {
        Some(UpdateCommand::Main) => "uiua update main",
        Some(UpdateCommand::Pre) => "uiua update pre",
        None => "uiua update",
    };
    let (status, local, remote) = if main {
        let remote = serde_json::from_reader::<_, Commit>(
            get("https://api.github.com/repos/uiua-lang/uiua/commits/latest")?
                .body_mut()
                .as_reader(),
        )?
        .sha;
        let local = COMMIT_HASH
            .ok_or("Missing commit hash for your Uiua build, so cannot compare with main!")?;
        let status = if local == remote {
            UpdateStatus::Current
        } else if check {
            #[derive(Deserialize)]
            struct Comparison {
                status: String,
            }
            let comparison: Comparison = serde_json::from_reader(
                get(&format!(
                    "https://api.github.com/repos/uiua-lang/uiua/compare/{local}...{remote}"
                ))?
                .body_mut()
                .as_reader(),
            )?;
            match comparison.status.as_str() {
                "behind" => UpdateStatus::LocalNewer,
                "ahead" => UpdateStatus::Available,
                _ => UpdateStatus::Diverged,
            }
        } else {
            UpdateStatus::Available
        };
        (
            status,
            local.chars().take(8).collect::<String>(),
            remote.chars().take(8).collect::<String>(),
        )
    } else {
        let local = Version::parse(uiua::VERSION)?;
        let remote = Version::parse(&release.tag_name)?;
        let status = if local == remote {
            UpdateStatus::Current
        } else if check {
            match local.cmp_precedence(&remote) {
                Ordering::Equal => UpdateStatus::Current,
                Ordering::Greater => UpdateStatus::LocalNewer,
                Ordering::Less => UpdateStatus::Available,
            }
        } else {
            UpdateStatus::Available
        };
        (status, local.to_string(), remote.to_string())
    };
    match status {
        UpdateStatus::Current if main => {
            println!(
                "Your Uiua build ({local}) {} the latest main branch release!",
                "matches".bright_green().bold()
            );
            return Ok(());
        }
        UpdateStatus::Current => {
            println!(
                "You are on Uiua {local}, which is the {}{} version!",
                "newest".bright_green().bold(),
                if matches!(command, Some(UpdateCommand::Pre)) || remote.contains('-') {
                    " pre-release"
                } else {
                    ""
                }
            );
            return Ok(());
        }
        UpdateStatus::LocalNewer if main => {
            println!(
                "Your Uiua build ({local}) is {} than latest main ({remote})!",
                "newer".bright_green().bold()
            );
            return Ok(());
        }
        UpdateStatus::LocalNewer => {
            println!(
                "You are on Uiua {local}, which is {} than the newest{} version ({remote})!",
                "newer".bright_green().bold(),
                if matches!(command, Some(UpdateCommand::Pre)) || remote.contains('-') {
                    " pre-release"
                } else {
                    ""
                }
            );
            return Ok(());
        }
        UpdateStatus::Available | UpdateStatus::Diverged => {}
    }
    let features = [
        ("audio", cfg!(feature = "audio")),
        ("webcam", cfg!(feature = "webcam")),
        ("window", cfg!(feature = "window")),
    ];
    let full = features.iter().all(|&(_, enabled)| enabled);
    let no_binary = || {
        let repo = "https://github.com/uiua-lang/uiua";
        let mut install = match command {
            Some(UpdateCommand::Main) => format!("cargo install --git {repo} --branch main uiua"),
            Some(UpdateCommand::Pre) => format!("cargo install --git {repo} --tag {remote} uiua"),
            None => format!("cargo install uiua --version {remote}"),
        };
        if !cfg!(feature = "default") {
            install.push_str(" --no-default-features -F binary");
        }
        if full {
            install.push_str(" -F full");
        } else {
            for (name, enabled) in features {
                if enabled {
                    install.push_str(" -F ");
                    install.push_str(name);
                }
            }
        }
        format!(
            "No matching Uiua {remote} binary for {}/{}.\nRun `{install}` to build from source.",
            env::consts::OS,
            env::consts::ARCH
        )
    };
    let target = match (env::consts::OS, env::consts::ARCH) {
        ("linux", "x86_64") if cfg!(target_env = "gnu") => "x86_64-unknown-linux-gnu",
        ("linux", "aarch64") if cfg!(target_env = "gnu") => "aarch64-unknown-linux-gnu",
        ("macos", "x86_64") => "x86_64-apple-darwin",
        ("macos", "aarch64") => "aarch64-apple-darwin",
        ("windows", "x86_64") if cfg!(target_env = "msvc") => "x86_64-pc-windows-msvc",
        ("windows", "aarch64") if cfg!(target_env = "msvc") => "aarch64-pc-windows-msvc",
        _ => return Err(no_binary().into()),
    };
    let asset = |suffix: &str| {
        let suffix = format!("-{target}{suffix}.zip");
        (release.assets.iter()).find(|a| a.name.starts_with("uiua-") && a.name.ends_with(&suffix))
    };
    let asset = if cfg!(target_os = "linux") && !full {
        asset("-minimal").or_else(|| asset("-no-audio"))
    } else {
        asset("")
    }
    .ok_or_else(no_binary)?;

    if matches!(status, UpdateStatus::Diverged) {
        println!(
            "Your Uiua build ({local}) {} from latest main\n\
            Run `{update_command}` to install latest main ({remote})",
            "diverges".bright_magenta().bold()
        );
        return Ok(());
    }
    println!(
        "{} available: {local} → {}",
        "Update".bright_green(),
        remote.bright_green().bold()
    );
    if check {
        println!("Run `{update_command}` to update");
        if !main {
            println!("Changelog: https://github.com/uiua-lang/uiua/blob/main/changelog.md");
        }
        return Ok(());
    }

    // Download
    let mut archive = tempfile::tempfile()?;
    let (send, recv) = mpsc::channel();
    thread::scope(|s| {
        let archive = &mut archive;
        s.spawn(move || {
            _ = send.send(get(&asset.browser_download_url).and_then(|mut resp| {
                io::copy(&mut resp.body_mut().as_reader(), archive).map_err(ureq::Error::Io)
            }));
        });
        let mut n = 1;
        let mut glyphs: Vec<_> = Primitive::non_deprecated()
            .filter_map(|p| {
                p.glyph()
                    .map(|g| uiua::color::Color::primitive(p, None).on_terminal(g.to_string()))
            })
            .collect();
        let mut rng = rand::rng();
        loop {
            match recv.recv_timeout(Duration::from_millis(500)) {
                Ok(result) => break result,
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    glyphs.shuffle(&mut rng);
                    let [a, b, c, d, e, f, ..] = glyphs.as_slice() else {
                        unreachable!()
                    };
                    print!("\r{a}{b}{c} Downloading {} {d}{e}{f}\r", asset.name);
                    _ = stdout().flush();
                    n = (n + 1) % 3;
                }
                Err(mpsc::RecvTimeoutError::Disconnected) => {
                    break Err(ureq::Error::Io(io::Error::other(
                        "Download thread disconnected",
                    )));
                }
            }
        }
    })?;
    println!("\rDownloaded {}!{:9}", asset.name, "");
    // Get the binary
    let mut archive = zip::ZipArchive::new(archive)?;
    let binary_name = format!("uiua{}", env::consts::EXE_SUFFIX);
    let current_exe = env::current_exe()?;
    // Release archives may contain the build directory as well as the filename
    let index = (0..archive.len())
        .find(|&i| {
            archive.by_index(i).is_ok_and(|file| {
                !file.is_dir() && Path::new(file.name()).file_name() == Some(binary_name.as_ref())
            })
        })
        .ok_or("Release archive does not contain the Uiua binary")?;
    let mut executable = tempfile::Builder::new()
        .prefix(".uiua-update-")
        .suffix(env::consts::EXE_SUFFIX)
        .tempfile_in(
            current_exe
                .parent()
                .ok_or("Executable has no parent directory")?,
        )?;
    io::copy(&mut archive.by_index(index)?, executable.as_file_mut())?;
    executable.as_file().sync_all()?;
    fs::set_permissions(executable.path(), fs::metadata(&current_exe)?.permissions())?;
    // Close the writable file handle before executing it (required on Unix)
    let executable = executable.into_temp_path();
    // Ensure the new executable is runnable
    let output = Command::new(&executable).arg("--version").output()?;
    if !output.status.success() {
        return Err(format!(
            "Downloaded Uiua binary cannot run on this system: {}",
            String::from_utf8_lossy(&output.stderr).trim()
        )
        .into());
    }
    // Replace
    self_replace::self_replace(&executable)?;
    println!("Updated Uiua to {}", release.tag_name);
    Ok(())
}
