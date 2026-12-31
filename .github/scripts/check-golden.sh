#!/usr/bin/env bash
# Check the golden Crystal project with the compiler alone, without the tier.
set -euo pipefail
cd "$(dirname "$0")/../../test/golden/crmod"
crystal tool format --check src spec
crystal build --no-codegen src/crmod.cr
crystal spec
