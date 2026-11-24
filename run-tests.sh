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

for test_file in tests/test-regexp.sps tests/test-static.sps tests/test-differential.sps tests/test-nfa.sps; do
    scheme --libdirs "$CHEZSCHEMELIBDIRS:." --script "$test_file"
done
