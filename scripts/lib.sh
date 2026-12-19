# shellcheck shell=bash

# Helpers sourced by the scripts in this directory

# The repository root and `nix` with flakes, for machines that do not enable
# them yet
flake_root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
nix_cmd=(nix --extra-experimental-features "nix-command flakes")

# Colours only on a terminal, and never with `NO_COLOR`
red='' reset=''
if [[ -t 2 && -z ${NO_COLOR:-} && ${TERM:-} != "dumb" ]]; then
    red=$'\e[31;1m' reset=$'\e[0m'
fi

# Print an error to stderr. Each further argument is a line indented under the
# message.
error() {
    printf '%serror:%s %s\n' "$red" "$reset" "$1" >&2
    shift
    if (($# > 0)); then
        printf '       %s\n' "$@" >&2
    fi
}

# Print an error and exit
die() {
    error "$@"
    exit 1
}

# Print the step the script is on
step() {
    printf '%s...\n' "$*" >&2
}
