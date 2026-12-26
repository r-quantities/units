#!/bin/sh
# Copies the sources of udu++ into src/udupp and embeds its database. A copy of
# the database goes to inst/share, for users who want to modify it.
# The licenses are in inst/COPYRIGHTS.
#
# Usage: tools/update-udupp.sh [--dev]
#
# The repository of udu++ is cloned into tools/udupp, if it is not there. The
# last release is copied, and the repository goes back to main. With --dev,
# what is checked out is copied instead, even if it is not committed; if that
# is main, it is updated first.
set -e
url=https://github.com/r-quantities/udupp.git
dev=no
case $#:$1 in
  0:) ;;
  1:--dev) dev=yes ;;
  *) echo "Usage: $0 [--dev]" >&2; exit 2 ;;
esac

cd "$(dirname "$0")/.."
from=tools/udupp
to=src/udupp
# Without its own repository, git would act on that of the package
[ -e "$from/.git" ] || git clone "$url" "$from"

if [ $dev = yes ]; then
  if [ "$(git -C "$from" symbolic-ref -q --short HEAD)" = main ]; then
    git -C "$from" pull --ff-only
  fi
else
  if [ -n "$(git -C "$from" status --porcelain)" ]; then
    echo "$from has changes that are not committed (see --dev)" >&2
    exit 1
  fi
  git -C "$from" fetch --tags
  tag=$(git -C "$from" tag --list 'v*' --sort=-version:refname |
    grep -v -e - | head -n 1)
  if [ -z "$tag" ]; then
    echo "udu++ has no releases yet (see --dev)" >&2
    exit 1
  fi
  trap 'git -C "$from" checkout --quiet main' EXIT
  git -C "$from" checkout --quiet "$tag"
fi

rm -rf "$to"
mkdir -p "$to/udu" inst/share
cp "$from"/include/udu/udu.hpp "$to/udu/"
cp "$from"/src/*.cpp "$from"/src/*.hpp "$to/"
cmake -DINPUT="$PWD/$from/data/units.yaml" -DOUTPUT="$PWD/$to/builtin.cpp" \
  -P "$from/cmake/embed.cmake"
cp "$from/data/units.yaml" inst/share/
echo "Copied udu++ $(git -C "$from" describe --tags --always --dirty)"
