#!/usr/bin/env bash
set -euo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
cd "$script_dir"

if [[ ! -x "./tools/sbt" ]]; then
  echo "Cannot start SC4 Menu Builder: ./tools/sbt is missing or not executable." >&2
  exit 1
fi

sbt_args=(-Dsbt.supershell=false)
if [[ "$(uname -s)" == "Darwin" ]]; then
  icon_path="$script_dir/packaging/icons/png/sc4-menu-builder-512.png"
  sbt_args+=("-J-Xdock:name=SC4 Menu Builder")
  if [[ -f "$icon_path" ]]; then
    sbt_args+=("-J-Xdock:icon=$icon_path")
  fi
fi

exec ./tools/sbt "${sbt_args[@]}" "Compile / runMain ch.jevans.sc4menu.ui.MainApp"
