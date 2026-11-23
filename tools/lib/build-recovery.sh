# Shared guards for explicit build recovery. Callers use Bash with set -euo pipefail.
recovery_fail() {
  echo "Build recovery refused: $*" >&2
  exit 1
}

recovery_directory() {
  local path="$1"
  [[ ! -L "$path" ]] || recovery_fail "symlinked directory: $path"
  [[ ! -e "$path" || -d "$path" ]] || recovery_fail "not a directory: $path"
  if [[ -d "$path" ]]; then
    [[ "$(cd -- "$path" && pwd -P)" == "$path" ]] || recovery_fail "directory escaped repository: $path"
  fi
}

recovery_idle() {
  local pattern status
  # pgrep takes an ERE; quote every metacharacter in the literal launcher path.
  pattern="$(printf '%s' "$root_dir/tools/sbt-launch.jar" | sed 's/[][\\.^$*+?(){}|]/\\&/g')"
  if pgrep -f "$pattern" >/dev/null 2>&1; then
    recovery_fail "a project sbt process is running; stop it first"
  else
    status=$?
    [[ "$status" == 1 ]] || recovery_fail "cannot determine whether sbt is running (pgrep status $status)"
  fi
}

recovery_initialize() {
  recovery_directory "$root_dir/target"
  recovery_directory "$root_dir/.build-cache"
  recovery_directory "$root_dir/.build-cache/quarantine"
  recovery_idle
  mkdir -p "$root_dir/.build-cache"
  recovery_lock="$root_dir/.build-cache/recovery.lock"
  mkdir "$recovery_lock" 2>/dev/null || recovery_fail "another recovery holds $recovery_lock; inspect a stale lock manually"
  trap 'rmdir "$recovery_lock"' EXIT
  recovery_idle
}

recovery_owned() {
  local candidate="$1" marker="$1/.sc4-build-quarantine"
  [[ "${candidate##*/}" == rebuild-* ]] || return 1
  [[ -d "$candidate" && ! -L "$candidate" && -f "$marker" && ! -L "$marker" ]] || return 1
  [[ "$(cat -- "$marker")" == 'SC4 Menu Builder build quarantine v1' ]]
}
