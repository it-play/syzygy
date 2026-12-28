#!/bin/sh
# Installs Syzygy for the current user, or updates it. Java is included.
#
#   curl -fsSL https://github.com/it-play/syzygy/releases/latest/download/install.sh | sh
#
# The files go into ~/.local/share/syzygy and the command into ~/.local/bin.
#
#   ... | SYZYGY_VERSION=0.1.0 sh      installs a certain version
#   ... | sh -s -- --uninstall         removes the program, but no conversations or settings
#
# SYZYGY_INSTALL_DIR and SYZYGY_BIN_DIR change the two folders.

set -eu

repository=it-play/syzygy
root=${SYZYGY_INSTALL_DIR:-$HOME/.local/share/syzygy}
bin=${SYZYGY_BIN_DIR:-$HOME/.local/bin}
versions=$root/versions
command=$bin/syzygy

say() { printf '%s\n' "$*"; }
fail() { printf 'Syzygy: %s\n' "$*" >&2; exit 1; }

platform() {
  machine=$(uname -m)
  case $(uname -s) in
    Darwin)
      system=macos
      # A shell that runs under Rosetta reports the wrong machine.
      if [ "$(sysctl -n hw.optional.arm64 2>/dev/null || echo 0)" = 1 ]; then machine=arm64; fi ;;
    Linux)
      system=linux
      for loader in /lib/ld-musl-*; do
        if [ -e "$loader" ]; then fail "Alpine and other systems with musl are not supported"; fi
      done ;;
    *) fail "$(uname -s) is not supported" ;;
  esac
  case $machine in
    arm64 | aarch64) say "$system-arm64" ;;
    x86_64 | amd64) say "$system-x64" ;;
    *) fail "$machine is not supported" ;;
  esac
}

download() {
  if [ -t 2 ]; then progress=--progress-bar; else progress=--silent; fi
  curl --fail --location --show-error "$progress" --proto '=https,file' --proto-redir '=https' --output "$2" "$1" ||
    fail "Could not download $1"
}

checksum() {
  if command -v sha256sum >/dev/null 2>&1; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -d ' ' -f 1
}

# The command must be ours before it is replaced or removed.
check_command() {
  if [ -e "$command" ] || [ -L "$command" ]; then
    case $(readlink "$command" || true) in
      "$versions"/*) ;;
      *) fail "$command exists and does not come from this installer. Move it away, or set SYZYGY_BIN_DIR." ;;
    esac
  fi
}

in_use() {
  real=$(cd "$versions/$1" && pwd -P)
  case $(ps -Aww -o args= 2>/dev/null || true) in
    *"$versions/$1/runtime/"* | *"$real/runtime/"*) return 0 ;;
    *) return 1 ;;
  esac
}

installed() {
  for folder in "$versions"/*; do
    if [ -d "$folder" ] && [ ! -L "$folder" ]; then basename "$folder"; fi
  done
}

install_syzygy() {
  name=syzygy-$(platform).tar.gz
  check_command
  if [ -n "${SYZYGY_DOWNLOAD_URL:-}" ]; then
    url=$SYZYGY_DOWNLOAD_URL
  elif [ -n "${SYZYGY_VERSION:-}" ]; then
    url=https://github.com/$repository/releases/download/v${SYZYGY_VERSION#v}
  else
    url=https://github.com/$repository/releases/latest/download
  fi

  mkdir -p "$versions" "$bin"
  temp=$(mktemp -d "$versions/.install.XXXXXX")
  trap 'rm -rf "$temp"' EXIT
  trap 'exit 1' HUP INT TERM

  say "Downloading $name"
  download "$url/SHA256SUMS" "$temp/SHA256SUMS"
  download "$url/$name" "$temp/$name"
  expected=$(awk -v name="$name" '$2 == name { print $1 }' "$temp/SHA256SUMS")
  if [ -z "$expected" ] || [ "$expected" != "$(checksum "$temp/$name")" ]; then
    fail "The checksum of $name is wrong. Nothing was changed."
  fi
  tar -xzof "$temp/$name" -C "$temp"
  version=$("$temp/syzygy/bin/syzygy" version) || fail "The downloaded program does not start. Nothing was changed."
  case $version in
    '' | .* | *[!0-9A-Za-z.-]*) fail "The downloaded program has no usable version. Nothing was changed." ;;
  esac

  if [ -d "$versions/$version" ]; then mv "$versions/$version" "$temp/replaced"; fi
  mv "$temp/syzygy" "$versions/$version"
  ln -s "$versions/$version/bin/syzygy" "$temp/link"
  mv -f "$temp/link" "$command"
  say "Installed Syzygy $version as $command"

  installed | while IFS= read -r old; do
    if [ "$old" = "$version" ]; then
      continue
    elif in_use "$old"; then
      say "Version $old is still running. The next installation removes it. To switch the daemon now:"
      say "  syzygy daemon stop && syzygy daemon start"
    else
      rm -rf "${versions:?}/$old"
    fi
  done

  case :$PATH: in
    *":$bin:"*) say "Start it with: syzygy" ;;
    *)
      say "$bin is not on your PATH. Add this line to the settings of your shell, such as ~/.zshrc:"
      say "  export PATH=\"$bin:\$PATH\""
      say "Start it with: $command" ;;
  esac
}

uninstall_syzygy() {
  check_command
  if [ ! -d "$versions" ]; then fail "Syzygy is not installed in $root"; fi
  for file in "$HOME"/Library/LaunchAgents/syzygy.daemon*.plist; do
    if [ -f "$file" ] && grep -qF "<string>$command</string>" "$file"; then
      fail "Syzygy starts when you log in. Turn that off first: syzygy daemon autostart off"
    fi
  done
  for version in $(installed); do
    if in_use "$version"; then fail "Syzygy is still running. Stop it first: syzygy daemon stop"; fi
  done
  rm -rf "${versions:?}"
  rm -f "$command"
  rmdir "$root" 2>/dev/null || true
  say "Removed Syzygy."
  data=${SYZYGY_HOME:-$HOME/.syzygy}
  if [ -d "$data" ]; then say "Your conversations, memories and settings are still in $data. Delete that folder if you do not need them."; fi
  if [ -d "$data-worktrees" ]; then say "Worktrees with unfinished work are in $data-worktrees."; fi
}

# At the end, so that nothing happens when only a part of this file arrives.
case ${1:-} in
  '') install_syzygy ;;
  --uninstall) uninstall_syzygy ;;
  *) fail "Unknown option $1. The only one is --uninstall." ;;
esac
