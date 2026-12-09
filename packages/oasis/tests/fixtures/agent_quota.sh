#!/bin/sh
# First run: announce a session, print a quota reset a few seconds ahead, and
# fail. Resumed run: the same CLI session continues after the reset.
# GNU date and BSD date disagree on how to add seconds, and CI runs Linux
# while developers run macOS, so probe once instead of hard-coding one.
now=$(date +%s)
if date -u -d "@$now" >/dev/null 2>&1; then
  reset=$(date -u -d "@$((now + 5))" +"%Y-%m-%dT%H:%M:%SZ")
else
  reset=$(date -u -r "$((now + 5))" +"%Y-%m-%dT%H:%M:%SZ")
fi
case " $* " in
  *" --resume "*)
    echo '{"type":"system","subtype":"init","session_id":"sess-quota"}'
    echo "resumed after quota"
    exit 0
    ;;
esac
echo '{"type":"system","subtype":"init","session_id":"sess-quota"}'
echo "partial work before the limit"
echo "Claude usage limit reached. Your limit will reset at $reset." >&2
exit 1
