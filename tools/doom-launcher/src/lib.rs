use std::ffi::{OsStr, OsString};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Frontend {
    Editor,
    GuiEditor,
    Client,
    GuiClient,
}

impl Frontend {
    fn gui(self) -> bool {
        matches!(self, Self::GuiEditor | Self::GuiClient)
    }
    fn client(self) -> bool {
        matches!(self, Self::Client | Self::GuiClient)
    }
}

#[derive(Debug)]
struct Configuration {
    powershell: PathBuf,
    bootstrap: PathBuf,
    emacs: PathBuf,
    gui_emacs: PathBuf,
    client: PathBuf,
    compiler: PathBuf,
    native: bool,
    server: PathBuf,
}

impl Configuration {
    fn parse(text: &str) -> Result<Self, String> {
        let fields: Vec<_> = text.lines().collect();
        if fields.len() != 9
            || fields[0] != "dotfiles-emacs-1"
            || fields[1..].iter().any(|field| field.is_empty())
            || !matches!(fields[7], "true" | "false")
        {
            return Err("Invalid managed Emacs configuration. Run install.ps1.".into());
        }
        Ok(Self {
            powershell: fields[1].into(),
            bootstrap: fields[2].into(),
            emacs: fields[3].into(),
            gui_emacs: fields[4].into(),
            client: fields[5].into(),
            compiler: fields[6].into(),
            native: fields[7] == "true",
            server: fields[8].into(),
        })
    }

    fn command(&self, executable: &Path, hidden: bool) -> Result<Command, String> {
        let mut command = Command::new(executable);
        command.env_remove("ALTERNATE_EDITOR");
        let path = runtime_path(&self.compiler, std::env::var_os("PATH").as_deref())
            .map_err(|error| format!("Invalid Emacs runtime PATH: {error}"))?;
        command.env("PATH", path);
        #[cfg(windows)]
        {
            use std::os::windows::ffi::OsStrExt;
            #[link(name = "kernel32")]
            extern "system" {
                fn SetDllDirectoryW(path: *const u16) -> i32;
            }
            let directory: Vec<_> = self
                .compiler
                .join("bin")
                .as_os_str()
                .encode_wide()
                .chain(Some(0))
                .collect();
            if unsafe { SetDllDirectoryW(directory.as_ptr()) } == 0 {
                return Err(format!(
                    "Cannot set Emacs DLL directory: {}",
                    std::io::Error::last_os_error()
                ));
            }
        }
        if self.native {
            command.env("EMACS_NATIVE_COMP_ROOT", &self.compiler);
        } else {
            command.env_remove("EMACS_NATIVE_COMP_ROOT");
        }
        #[cfg(windows)]
        if hidden {
            use std::os::windows::process::CommandExt;
            command.creation_flags(0x0800_0000);
        }
        #[cfg(not(windows))]
        let _ = hidden;
        Ok(command)
    }
}

fn runtime_path(
    compiler: &Path,
    inherited: Option<&OsStr>,
) -> Result<OsString, std::env::JoinPathsError> {
    let bin = compiler.join("bin");
    let normalize = |path: &Path| {
        path.to_string_lossy()
            .trim()
            .trim_matches('"')
            .replace('\\', "/")
            .trim_end_matches('/')
            .to_ascii_lowercase()
    };
    let key = normalize(&bin);
    std::env::join_paths(
        inherited
            .into_iter()
            .flat_map(std::env::split_paths)
            .filter(|path| !path.as_os_str().is_empty() && normalize(path) != key)
            .chain(std::iter::once(bin)),
    )
}

#[derive(Debug, PartialEq)]
enum Request {
    Standalone,
    Client { existing_only: bool },
}

fn option_tokens(arguments: &[OsString]) -> Vec<&OsString> {
    let mut result = Vec::new();
    let mut operand = false;
    for argument in arguments {
        if operand {
            operand = false;
            continue;
        }
        if argument == "--" {
            break;
        }
        if argument.to_string_lossy().starts_with('-') {
            result.push(argument);
            operand = matches!(
                argument.to_str(),
                Some(
                    "-e" | "--eval"
                        | "-f"
                        | "--server-file"
                        | "-s"
                        | "--socket-name"
                        | "-d"
                        | "--display"
                        | "-F"
                        | "--frame-parameters"
                        | "-l"
                        | "--load"
                        | "-L"
                        | "--directory"
                        | "--script"
                        | "-a"
                        | "--alternate-editor"
                )
            );
        }
    }
    result
}

fn classify(frontend: Frontend, arguments: &[OsString]) -> Result<Request, String> {
    let options = option_tokens(arguments);
    if !frontend.client()
        && options.iter().any(|argument| {
            matches!(
                argument.to_str(),
                Some(
                    "-q" | "-Q"
                        | "--no-init-file"
                        | "--quick"
                        | "--batch"
                        | "-batch"
                        | "--script"
                        | "--version"
                        | "-V"
                        | "--help"
                        | "-h"
                )
            ) || argument.to_string_lossy().starts_with("--script=")
        })
    {
        return Ok(Request::Standalone);
    }
    if options.iter().any(|argument| {
        let value = argument.to_string_lossy();
        value.starts_with("-a") || value.starts_with("--alternate-editor")
    }) {
        return Err("Alternate editors bypass managed activation; use -q for an explicit standalone editor.".into());
    }
    let existing_only = options.iter().any(|argument| {
        let value = argument.to_string_lossy();
        matches!(
            value.as_ref(),
            "-e" | "--eval"
                | "-f"
                | "--server-file"
                | "-s"
                | "--socket-name"
                | "--help"
                | "--version"
                | "-h"
                | "-V"
        ) || value.starts_with("--eval")
            || value.starts_with("--server-file=")
            || value.starts_with("--socket-name=")
            || (frontend.client()
                && (value.starts_with("-e") || value.starts_with("-f") || value.starts_with("-s")))
    });
    if !frontend.client() {
        for argument in &options {
            let value = argument.to_string_lossy();
            if value.starts_with('-')
                && !matches!(
                    value.as_ref(),
                    "-e" | "--eval" | "-t" | "-nw" | "--no-window-system"
                )
                && !value.starts_with("--eval=")
            {
                return Err(format!("Unsupported managed editor option {value}. Use emacsclient for client options, or explicit -q/--batch for a standalone editor."));
            }
        }
    }
    Ok(Request::Client { existing_only })
}

fn client_arguments(frontend: Frontend, arguments: &[OsString], server: &Path) -> Vec<OsString> {
    let mut result = vec!["--server-file".into(), server.as_os_str().into()];
    if !frontend.client() {
        let eval = matches!(
            classify(frontend, arguments),
            Ok(Request::Client {
                existing_only: true
            })
        );
        if !eval {
            if arguments
                .iter()
                .take_while(|arg| *arg != "--")
                .any(|arg| matches!(arg.to_str(), Some("-t" | "-nw" | "--no-window-system")))
            {
                result.push("--tty".into());
            } else {
                result.extend(["--reuse-frame".into(), "--no-wait".into()]);
            }
        }
        let mut literal = false;
        for arg in arguments {
            if arg == "--" {
                literal = true;
            }
            result.push(
                if !literal && matches!(arg.to_str(), Some("-nw" | "--no-window-system")) {
                    "--tty".into()
                } else {
                    arg.clone()
                },
            );
        }
    } else {
        result.extend_from_slice(arguments);
    }
    result
}

fn probe(configuration: &Configuration, server: &Path) -> Result<bool, String> {
    if !server.is_file() {
        return Ok(false);
    }
    let mut child = configuration
        .command(&configuration.client, true)?
        .args([
            OsStr::new("--server-file"),
            server.as_os_str(),
            OsStr::new("--eval"),
            OsStr::new("(emacs-pid)"),
        ])
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|error| format!("Could not probe the accepted Emacs client: {error}"))?;
    let started = Instant::now();
    loop {
        match child.try_wait().map_err(|error| error.to_string())? {
            Some(_) => break,
            None if started.elapsed() >= Duration::from_secs(120) => {
                child.kill().map_err(|error| error.to_string())?;
                child.wait().map_err(|error| error.to_string())?;
                return Err(
                    "Existing Doom did not respond within two minutes; no daemon was started."
                        .into(),
                );
            }
            None => std::thread::sleep(Duration::from_millis(10)),
        }
    }
    let output = child
        .wait_with_output()
        .map_err(|error| error.to_string())?;
    if !output.status.success() {
        return Ok(false);
    }
    let response = String::from_utf8_lossy(&output.stdout);
    if response.trim().parse::<u32>().is_err() {
        return Err(format!(
            "Unexpected Emacs probe response: {}",
            response.trim()
        ));
    }
    Ok(true)
}

fn run(
    configuration: &Configuration,
    frontend: Frontend,
    arguments: &[OsString],
) -> Result<i32, String> {
    let request = classify(frontend, arguments)?;
    if request == Request::Standalone {
        let batch = arguments.iter().any(|arg| {
            matches!(
                arg.to_str(),
                Some("--batch" | "-batch" | "--script" | "--version" | "-V" | "--help" | "-h")
            ) || arg.to_string_lossy().starts_with("--script=")
        });
        let executable = if frontend.gui() && !batch {
            &configuration.gui_emacs
        } else {
            &configuration.emacs
        };
        let status = configuration
            .command(executable, frontend.gui())?
            .args(arguments)
            .status()
            .map_err(|error| format!("Could not start the accepted Emacs runtime: {error}"))?;
        return Ok(status.code().unwrap_or(1));
    }
    let environment_server =
        std::env::var_os("EMACS_SERVER_FILE").filter(|value| !value.is_empty());
    let server = environment_server
        .as_deref()
        .map(Path::new)
        .unwrap_or(&configuration.server);
    let custom_server = server != configuration.server;
    let existing_only = matches!(
        request,
        Request::Client {
            existing_only: true
        }
    ) || custom_server;
    if !existing_only && !probe(configuration, server)? {
        let directory = configuration
            .server
            .parent()
            .ok_or("Managed server has no parent directory.")?;
        std::fs::create_dir_all(directory)
            .map_err(|error| format!("Cannot create Doom startup log directory: {error}"))?;
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map_err(|error| error.to_string())?
            .as_nanos();
        let log_path = directory.join(format!("doom-startup-{}-{stamp}.log", std::process::id()));
        let log = std::fs::File::create(&log_path)
            .map_err(|error| format!("Cannot create Doom startup log: {error}"))?;
        let errors = log
            .try_clone()
            .map_err(|error| format!("Cannot share Doom startup log: {error}"))?;
        // The daemon may inherit these handles after PowerShell exits. Pipes would keep the frontend alive.
        let status = configuration
            .command(&configuration.powershell, true)?
            .args([
                OsStr::new("-NoLogo"),
                OsStr::new("-NoProfile"),
                OsStr::new("-NonInteractive"),
                OsStr::new("-File"),
                configuration.bootstrap.as_os_str(),
                OsStr::new("-EnsureDoom"),
            ])
            .stdin(Stdio::null())
            .stdout(Stdio::from(log))
            .stderr(Stdio::from(errors))
            .status()
            .map_err(|error| format!("Could not start managed Doom bootstrap: {error}"))?;
        if !status.success() {
            let diagnostics = std::fs::read_to_string(&log_path).map_err(|error| {
                format!(
                    "Doom startup failed; cannot read {}: {error}",
                    log_path.display()
                )
            })?;
            return Err(format!(
                "Doom startup failed ({}): {diagnostics}",
                log_path.display()
            ));
        }
        if !probe(configuration, server)? {
            return Err("Managed Doom bootstrap returned without a reachable server.".into());
        }
    }
    let arguments = client_arguments(frontend, arguments, server);
    let mut command = configuration.command(&configuration.client, frontend.gui())?;
    command.args(arguments);
    if frontend.gui() {
        let output = command
            .output()
            .map_err(|error| format!("Could not run the accepted client: {error}"))?;
        if !output.status.success() {
            return Err(format!(
                "Emacs client failed: {}{}",
                String::from_utf8_lossy(&output.stderr),
                String::from_utf8_lossy(&output.stdout)
            ));
        }
        Ok(0)
    } else {
        command
            .status()
            .map(|status| status.code().unwrap_or(1))
            .map_err(|error| format!("Could not run the accepted client: {error}"))
    }
}

pub fn main_entry(frontend: Frontend) {
    let result = (|| {
        prevent_unrelated_stdio_inheritance()?;
        let executable = std::env::current_exe().map_err(|error| error.to_string())?;
        let file = executable.with_file_name("doom-launcher.paths");
        let text = std::fs::read_to_string(&file).map_err(|error| {
            format!("Cannot read {}: {error}. Run install.ps1.", file.display())
        })?;
        run(
            &Configuration::parse(&text)?,
            frontend,
            &std::env::args_os().skip(1).collect::<Vec<_>>(),
        )
    })();
    let code = match result {
        Ok(code) => code,
        Err(message) => {
            if frontend.gui() {
                show_error(&message);
            } else {
                eprintln!("{message}");
            }

            1
        }
    };
    std::process::exit(code);
}

#[cfg(windows)]
fn prevent_unrelated_stdio_inheritance() -> Result<(), String> {
    #[link(name = "kernel32")]
    extern "system" {
        fn GetStdHandle(kind: u32) -> isize;
        fn SetHandleInformation(handle: isize, mask: u32, flags: u32) -> i32;
    }
    // Command duplicates its requested standard handles. Do not also leak the originals into the daemon.
    for kind in [-10_i32, -11, -12] {
        let handle = unsafe { GetStdHandle(kind as u32) };
        if handle != 0 && handle != -1 && unsafe { SetHandleInformation(handle, 1, 0) } == 0 {
            return Err(format!(
                "Cannot isolate Emacs startup handles: {}",
                std::io::Error::last_os_error()
            ));
        }
    }
    Ok(())
}

#[cfg(not(windows))]
fn prevent_unrelated_stdio_inheritance() -> Result<(), String> {
    Ok(())
}

#[cfg(windows)]
fn show_error(message: &str) {
    use std::os::windows::ffi::OsStrExt;
    #[link(name = "user32")]
    extern "system" {
        fn MessageBoxW(window: isize, text: *const u16, title: *const u16, flags: u32) -> i32;
    }
    let wide = |text: &str| {
        OsStr::new(text)
            .encode_wide()
            .chain(Some(0))
            .collect::<Vec<_>>()
    };
    unsafe {
        MessageBoxW(0, wide(message).as_ptr(), wide("Doom Emacs").as_ptr(), 0x10);
    }
}

#[cfg(not(windows))]
fn show_error(message: &str) {
    eprintln!("{message}");
}

#[cfg(test)]
mod tests {
    use super::*;
    fn args(values: &[&str]) -> Vec<OsString> {
        values.iter().map(OsString::from).collect()
    }

    #[test]
    fn compiler_path_follows_system_tools_and_active_environments() {
        let compiler = Path::new("private-compiler");
        let bin = compiler.join("bin");
        let alternate =
            PathBuf::from(bin.to_string_lossy().replace('\\', "/").to_uppercase() + "/");
        let inherited = std::env::join_paths([
            bin.as_path(),
            Path::new("project-venv"),
            Path::new("system-python"),
            alternate.as_path(),
        ])
        .unwrap();
        let actual = runtime_path(compiler, Some(&inherited)).unwrap();
        assert_eq!(
            std::env::split_paths(&actual).collect::<Vec<_>>(),
            vec![
                PathBuf::from("project-venv"),
                PathBuf::from("system-python"),
                bin.clone(),
            ]
        );
        assert_eq!(runtime_path(compiler, Some(&actual)).unwrap(), actual);
        assert_eq!(
            std::env::split_paths(&runtime_path(compiler, None).unwrap()).collect::<Vec<_>>(),
            vec![bin]
        );
    }

    #[test]
    fn explicit_standalone_is_not_inferred_from_arbitrary_flags() {
        for option in [
            "-q",
            "-Q",
            "--no-init-file",
            "--quick",
            "--batch",
            "--script=x.el",
        ] {
            assert_eq!(
                classify(Frontend::Editor, &args(&[option])),
                Ok(Request::Standalone)
            );
        }
        assert!(classify(Frontend::Editor, &args(&["--debug-init"])).is_err());
        assert_eq!(
            classify(Frontend::Editor, &args(&["--", "-q"])),
            Ok(Request::Client {
                existing_only: false
            })
        );
    }

    #[test]
    fn evaluation_and_explicit_servers_never_bootstrap() {
        for arguments in [
            vec!["-e", "(emacs-pid)"],
            vec!["--eval=(emacs-pid)"],
            vec!["-f", "C:\\custom server"],
            vec!["--socket-name=custom"],
        ] {
            assert_eq!(
                classify(Frontend::Client, &args(&arguments)),
                Ok(Request::Client {
                    existing_only: true
                })
            );
        }
        assert!(classify(Frontend::Client, &args(&["--alternate-editor=emacs"])).is_err());
        assert!(classify(Frontend::Client, &args(&["-aemacs"])).is_err());
        assert_eq!(
            classify(Frontend::Client, &args(&["--help"])),
            Ok(Request::Client {
                existing_only: true
            })
        );
        assert_eq!(
            classify(Frontend::Editor, &args(&["--eval", "-q"])),
            Ok(Request::Client {
                existing_only: true
            })
        );
    }

    #[test]
    fn file_payloads_and_client_wait_modes_are_preserved() {
        let files = args(&["C:\\space path\\", "say \"hi\"", "--", "-q"]);
        assert_eq!(
            &client_arguments(
                Frontend::GuiEditor,
                &args(&["--", "-nw"]),
                Path::new("server")
            )[4..],
            &args(&["--", "-nw"])
        );
        let actual = client_arguments(Frontend::GuiEditor, &files, Path::new("server"));
        assert_eq!(&actual[4..], &files);
        let client = args(&["-c", "file.org"]);
        assert_eq!(
            &client_arguments(Frontend::Client, &client, Path::new("server"))[2..],
            &client
        );
        assert!(
            client_arguments(Frontend::Editor, &args(&["-nw"]), Path::new("server"))
                .contains(&"--tty".into())
        );
    }

    #[test]
    fn configuration_rejects_missing_or_ambiguous_values() {
        assert!(Configuration::parse("dotfiles-emacs-1\npwsh").is_err());
        assert!(Configuration::parse(
            "dotfiles-emacs-1\npwsh\nscript\nemacs\ngui\nclient\ncompiler\nfalse\nserver"
        )
        .is_ok());
    }
}
