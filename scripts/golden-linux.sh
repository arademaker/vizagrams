#!/bin/sh
# Golden tests as CI runs them: the Lean SVGs are written here (`lake exe golden`, in the docs
# package), then drawn and compared in an Ubuntu container with the packages of the CI
# workflow (.github/workflows/docs.yml): librsvg, ImageMagick 6 and the URW fonts, whose
# Nimbus Sans stands in for Helvetica. Text is drawn a little differently than on macOS, so
# a case can pass here and fail on Linux, or the other way round.
#
#     scripts/golden-linux.sh            # build the image (first run only), write, compare
#     scripts/golden-linux.sh --rebuild  # rebuild the image (e.g. after an Ubuntu update)
#
# Needs Docker (or a docker-compatible CLI) running.
set -eu

IMAGE=vizagrams-golden
ROOT=$(cd "$(dirname "$0")/.." && pwd)
OUT=docs/.lake/golden

if [ "${1:-}" = "--rebuild" ] || ! docker image inspect "$IMAGE" >/dev/null 2>&1; then
  # the ubuntu-latest of GitHub Actions (ubuntu-26.04 in 2026-12); keep them in step
  docker build -t "$IMAGE" - <<'DOCKERFILE'
FROM ubuntu:26.04
RUN apt-get update \
 && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
      python3 librsvg2-bin imagemagick fonts-urw-base35 fontconfig \
 && rm -rf /var/lib/apt/lists/*
DOCKERFILE
fi

cd "$ROOT"
(cd docs && lake exe golden .lake/golden)
docker run --rm -v "$ROOT":/repo -w /repo "$IMAGE" python3 scripts/golden.py "$OUT"
