#!/usr/bin/env bash

# Fail if there are untracked files under `modules/`: the flake only sees the
# files git knows about.

set -euo pipefail
# shellcheck source=scripts/lib.sh
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

# Run `mapfile` in this shell, not a subshell, so `files` survives the pipe
shopt -s lastpipe
git -C "$flake_root" ls-files --others --exclude-standard modules | mapfile -t files

if ((${#files[@]} > 0)); then
    printf -v quoted '%q ' "${files[@]}"
    die "untracked files under 'modules/' are not part of the flake:" \
        "${files[@]/#/  }" \
        "run 'git add -N ${quoted% }' to add them"
fi
