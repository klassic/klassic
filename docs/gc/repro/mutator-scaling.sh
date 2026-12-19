#!/usr/bin/env bash
# Usage: KLASSIC=target/release/klassic bash docs/gc/repro/mutator-scaling.sh [rounds]
set -euo pipefail
exec python3 "$(dirname "${BASH_SOURCE[0]}")/mutator-scaling.py" "$@"
