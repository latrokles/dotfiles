#!/usr/bin/env python3

import os
import pathlib

HOME = pathlib.Path.home()
DOTFILES = HOME / "src" / os.getlogin() / "dotfiles"
XDG_CONFIG = HOME / ".config"

CONFIG_DIR_BASED = [
    "git",
    "mpv",
    "openbox",
    "yt-dlp",
]

def main():
    setup_bin()
    setup_config_dir_based()
    setup_shell()
    setup_xorg()
    setup_emacs()


def setup_bin():
    link = HOME / "bin/unix"
    if link.exists():
        print(f"{link} already exists, skipping...")
        return

    target = DOTFILES / "bin/unix"
    print(f"creating symlink {link} -> {target}...", end="")
    link.symlink_to(target, target_is_directory=True)
    print("done!")
    

def setup_config_dir_based():
    for name in CONFIG_DIR_BASED:
        target = DOTFILES / "config" / name
        link = XDG_CONFIG / name

        if link.exists():
            print(f"{link} already exists, skipping...")
            continue

        print(f"creating symlink {link} -> {target}...", end="")
        link.symlink_to(target, target_is_directory=True)
        print("done!")


def setup_shell():
    zshenv = HOME / ".zshenv"
    if zshenv.exists():
        print(f"{zshenv} already exists, skipping...")
        return

    print(f"writing {zshenv}...", end="")
    zshenv.write_text(f"source {DOTFILES / 'config/shell/zshenv'}", encoding="utf8")
    print("done!")


def setup_xorg():
    link = HOME / ".xsession"
    if link.exists():
        print(f"{link} already exists, skipping...")
        return

    target = DOTFILES / "config/xorg/xsession"
    print(f"creating symlink {link} -> {target}...", end="")
    link.symlink_to(target)
    print("done!")


def setup_emacs():
    link = HOME / ".emacs.d"
    if link.exists():
        print(f"{link} already exists, skipping...")
        return

    target = DOTFILES / "config/emacs.d"
    print(f"creating symlink {link} -> {target}...", end="")
    link.symlink_to(target)
    print("done!")


if __name__ == "__main__":
    main()
