# Shared Bash argument boundary for contributor CLI wrappers. Source this file.
# sbt parses runMain's argument string itself. Quote each element for that grammar,
# rather than flattening shell arguments or using shell-specific printf %q escapes.
sc4_run_main() {
  local cli_repo="$1" cli_home="$2" command="runMain $3" argument escaped
  shift 3
  for argument in "$@"; do
    if [[ "$argument" == *$'\n'* || "$argument" == *$'\r'* ]]; then
      echo "sbt CLI arguments must not contain line breaks." >&2
      return 2
    fi
    escaped="${argument//\\/\\\\}"
    escaped="${escaped//\"/\\\"}"
    command+=" \"$escaped\""
  done
  SC4_MENU_BUILDER_HOME="$cli_home" "$cli_repo/tools/sbt" \
    "-J-Dsc4.menu.builder.home=$cli_home" -Djava.awt.headless=true "$command"
}
