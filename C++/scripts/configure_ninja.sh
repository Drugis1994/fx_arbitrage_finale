#!/bin/bash
# Configure a Ninja build directory for this project.
# Usage: ./scripts/configure_ninja.sh [build_dir] [extra_cmake_args...]

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"

BUILD_DIR="${1:-build-ninja}"
if [ $# -gt 0 ]; then
    shift
fi

cd "${ROOT_DIR}"
cmake -S . -B "${BUILD_DIR}" -G Ninja "$@"
