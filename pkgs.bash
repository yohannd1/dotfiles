#!/usr/bin/env bash

set -ue
progname=$(basename "$0")

exists() { command -v "$1" >/dev/null 2>/dev/null; }
isAndroid() { test "$(uname -o)" = Android; }

showHelp() {
  cat >&2 <<EOF
$progname: install packages

Usage: $progname <CATEGORY>
EOF
  exit 2
}

if [ $# != 1 ]; then
  showHelp
fi
category=$1

packages="CATEGORY,arch,ubuntu,termux
setup,git,git,git
setup,python3,python3,python3"

isArch() { true; } # TODO

if isAndroid; then
  pkgType=termux
  pkgCmd="pkg in"
elif isArch; then
  pkgType=arch
  pkgCmd="sudo pacman -Syy"
elif exists apt; then
  pkgType=ubuntu
  pkgCmd="sudo apt install"
else
  printf >&2 "I don't know what system this is!\n"
  exit 1
fi

matchExactIdx() {
  local i line
  i=2
  while read -r line; do
    if [ "$line" = "$1" ]; then
      printf "%d\n" "$i"
      return 0
      i=$((i+1))
    fi
  done
  printf -- "-1\n"
}

idx=$(printf "%s\n" "$packages" | head -n1 | tr ',' '\n' \
  | tail +2 | matchExactIdx "$pkgType")

if [ "$idx" = -1 ]; then
  printf >&2 "???\n"
  return 1
fi

pkgs=$(printf "%s\n" "$packages" | tail +2 | cut -d',' -f"$idx")
echo $pkgCmd $pkgs
