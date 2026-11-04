#!/bin/sh
# Run the ufo-regexp test suite.
# Usage: sh run-tests.sh
set -e
cd "$(dirname "$0")"

if [ ! -d .akku/lib ]; then
    echo "Installing dependencies with akku..."
    akku install
fi

. .akku/bin/activate

exec scheme --libdirs "$CHEZSCHEMELIBDIRS:." --script tests/test-regexp.sps
