#!/bin/sh
# Install unity-merge on Linux or macOS: download the latest release built for
# this machine into ~/.local/bin (or $UNITY_MERGE_DIR).
#
#   curl -fsSL https://raw.githubusercontent.com/Vierre3/unity-merge/main/install.sh | sh
set -eu

repo="${UNITY_MERGE_REPO:-Vierre3/unity-merge}"
dir="${UNITY_MERGE_DIR:-$HOME/.local/bin}"

case "$(uname -s)" in
  Linux) os=linux ;;
  Darwin) os=macos ;;
  *) echo "unity-merge: unsupported system $(uname -s); on Windows use install.ps1" >&2; exit 1 ;;
esac
case "$(uname -m)" in
  x86_64 | amd64) arch=x86_64 ;;
  arm64 | aarch64) arch=arm64 ;;
  *) echo "unity-merge: unsupported processor $(uname -m)" >&2; exit 1 ;;
esac

mkdir -p "$dir"
curl -fsSL "https://github.com/$repo/releases/latest/download/unity-merge-$os-$arch" -o "$dir/unity-merge"
chmod +x "$dir/unity-merge"
echo "Installed $("$dir/unity-merge" --version | head -n 1) in $dir"

case ":$PATH:" in
  *":$dir:"*) ;;
  *) echo "Add $dir to your PATH, for example: echo 'export PATH=\"$dir:\$PATH\"' >> ~/.profile" ;;
esac
echo "Then run 'unity-merge install' in a Unity repository, or 'unity-merge install --global' once for all of them."
