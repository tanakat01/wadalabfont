#!/bin/sh
set -eu

site_dir=${1:-_site}
repo_dir=$(git -C "$(dirname "$0")" rev-parse --show-toplevel)

# Start with an empty staging directory so obsolete files cannot be deployed.
mkdir "$site_dir"
site_dir=$(cd "$site_dir" && pwd)

git -C "$repo_dir" archive HEAD:docs | tar -xf - -C "$site_dir"
git -C "$repo_dir" archive HEAD fonts LICENSE.md | tar -xf - -C "$site_dir"
git -C "$repo_dir" archive --format=tar.gz --prefix=wadalab-fontkit/ \
    HEAD kit tools LICENSE.md > "$site_dir/wadalab-fontkit.tar.gz"

cd "$site_dir"
sha256sum wadalab-fontkit.tar.gz fonts/*.tar.gz fonts/bdf/*.bdf.gz > SHA256SUMS.txt
