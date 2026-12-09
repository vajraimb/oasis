#!/bin/sh
# One race seat: announce a session, write its own version of the shared file,
# and report where it ran. The other seat writes a different value.
echo '{"type":"system","subtype":"init","session_id":"sess-race-b"}'
echo "cwd=$(pwd)"
printf 'let value = "b"\n' > src/main.ml
echo "wrote b"
