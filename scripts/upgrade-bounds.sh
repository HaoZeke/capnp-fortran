#!/usr/bin/env bash
# Rebuild the unit runner with full runtime checks and run the upgrade suite.
#
# A near pointer has no far landing pad, so the pad segment stays 0.
# A processor may or may not evaluate the second operand of .and., so
# the guard cannot rely on either choice. The install used to put the
# segment index in that expression. The default build still returns the
# widened bytes. This step stops when that index is evaluated.
# Cap'n Proto 1.4.0 WireHelpers::zeroPointerAndFars clears a pad only
# when the pointer is far and the pad segment is writable.
set -euo pipefail
cd "$(dirname "$0")/.."
exec fpm test tester --flag "-fcheck=all" -- upgrade
