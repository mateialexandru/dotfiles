#![cfg_attr(all(windows, not(test)), windows_subsystem = "windows")]

use std::ffi::OsString;
use std::process::Command;

fn launcher_command(powershell: OsString, script: OsString, files: Vec<OsString>) -> Command {
    let mut command = Command::new(powershell);
    command.args(["-NoLogo", "-NoProfile", "-NonInteractive", "-File"]);
    command.arg(script).args(["-DoomClient", "-NoErrorDialog"]);
    command.args(files);
    #[cfg(windows)]
    {
        use std::os::windows::process::CommandExt;
        // Hide the console at creation, before PowerShell can process any flags.
        command.creation_flags(0x0800_0000);
    }
    command
}

fn run(mut arguments: impl Iterator<Item = OsString>) -> Result<(), String> {
    let powershell = arguments.next().ok_or("Missing PowerShell executable.")?;
    let script = arguments.next().ok_or("Missing Doom launcher script.")?;
    let output = launcher_command(powershell, script, arguments.collect())
        .output()
        .map_err(|error| format!("Could not start Doom Emacs: {error}"))?;
    if output.status.success() {
        return Ok(());
    }
    Err(format!(
        "Doom Emacs startup failed ({}).\n{}\n{}",
        output.status,
        String::from_utf8_lossy(&output.stderr).trim(),
        String::from_utf8_lossy(&output.stdout).trim()
    ))
}

#[cfg(windows)]
fn show_error(message: &str) {
    use std::os::windows::ffi::OsStrExt;
    #[link(name = "user32")]
    extern "system" {
        fn MessageBoxW(window: isize, text: *const u16, title: *const u16, flags: u32) -> i32;
    }
    let wide = |text: &str| {
        std::ffi::OsStr::new(text)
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

fn main() {
    if let Err(message) = run(std::env::args_os().skip(1)) {
        show_error(&message);
        std::process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn preserves_literal_file_arguments_and_disables_profiles_and_duplicate_dialogs() {
        let files = vec![
            OsString::from("C:\\space path\\"),
            OsString::from("say \"hi\""),
            OsString::from("C:\\name&other\\file.txt"),
        ];
        let command = launcher_command(
            "pwsh.exe".into(),
            "C:\\repo with spaces\\doom.ps1".into(),
            files.clone(),
        );
        let actual: Vec<_> = command.get_args().map(OsString::from).collect();
        let mut expected: Vec<OsString> = [
            "-NoLogo",
            "-NoProfile",
            "-NonInteractive",
            "-File",
            "C:\\repo with spaces\\doom.ps1",
            "-DoomClient",
            "-NoErrorDialog",
        ]
        .into_iter()
        .map(OsString::from)
        .collect();
        expected.extend(files);
        assert_eq!(actual, expected);
    }

    #[test]
    fn missing_launcher_inputs_are_explicit_errors() {
        assert_eq!(
            run(Vec::new().into_iter()),
            Err("Missing PowerShell executable.".into())
        );
        assert_eq!(
            run(vec!["pwsh.exe".into()].into_iter()),
            Err("Missing Doom launcher script.".into())
        );
    }

    #[test]
    fn process_creation_failure_is_not_reported_as_success() {
        let missing = std::env::temp_dir().join(format!(
            "dotfiles-missing-powershell-{}",
            std::process::id()
        ));
        assert!(!missing.exists());
        let result = run(vec![missing.into_os_string(), "doom.ps1".into()].into_iter());
        assert!(result
            .unwrap_err()
            .starts_with("Could not start Doom Emacs:"));
    }
}
