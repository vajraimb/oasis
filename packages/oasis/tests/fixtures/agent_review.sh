#!/bin/sh
# announces a CLI session and reports where it ran, like a resumed agent
echo '{"type":"system","subtype":"init","session_id":"sess-42"}'
echo "cwd=$(pwd)"
echo "args: $*"
