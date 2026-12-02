#![cfg(windows)]

use std::{env, fs, process::Command};

#[test]
fn doom_dispatches_actions_and_arguments_and_preserves_exit_codes() {
    let root = env::temp_dir().join(format!("sys doom fixture-{}", std::process::id()));
    fs::create_dir_all(root.join("config/doom")).unwrap();
    fs::create_dir_all(root.join("scripts")).unwrap();
    fs::write(root.join("config/doom/init.el"), "").unwrap();
    fs::write(root.join("install.sh"), "").unwrap();
    fs::write(
        root.join("scripts/invoke-doom.ps1"),
        "param([string]$Command, [string]$DoomDirectory, [string]$EmacsExecutable)\n\
         if ($EmacsExecutable) { throw 'Doom arguments were bound as the executable' }\n\
         Write-Output \"doom:$Command|$($args -join ',')\"\n\
         exit ([int]$env:SYS_DOOM_FIXTURE_EXIT)",
    )
    .unwrap();
    for (arguments, expected, code) in [
        (vec!["doom", "sync"], Some("doom:sync|"), 0),
        (vec!["doom", "doctor"], Some("doom:doctor|"), 0),
        (vec!["doom", "upgrade"], Some("doom:upgrade|"), 0),
        (vec!["doom", "upgrade", "-p"], Some("doom:upgrade|-p"), 0),
        (
            vec!["doom", "upgrade", "--help"],
            Some("doom:upgrade|--help"),
            0,
        ),
        (vec!["doom", "upgrade"], Some("doom:upgrade|"), 7),
        (vec!["doom"], None, 1),
        (vec!["doom", "invalid"], None, 1),
    ] {
        let output = Command::new(env!("CARGO_BIN_EXE_sys"))
            .args(arguments)
            .env("SYS_DOTFILES_DIR", &root)
            .env("SYS_DOOM_FIXTURE_EXIT", code.to_string())
            .output()
            .unwrap();
        let text = format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.status.code(), Some(code), "{text}");
        if let Some(expected) = expected {
            assert!(text.contains(expected), "{text}");
        } else {
            assert!(
                text.contains("upgrade") && !text.contains("doom:"),
                "{text}"
            );
        }
    }
    fs::remove_dir_all(root).unwrap();
}
