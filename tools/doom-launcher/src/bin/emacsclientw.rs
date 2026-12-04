#![cfg_attr(all(windows, not(test)), windows_subsystem = "windows")]

fn main() {
    doom_launcher::main_entry(doom_launcher::Frontend::GuiClient);
}
