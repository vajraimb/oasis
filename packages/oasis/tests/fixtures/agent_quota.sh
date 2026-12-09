#!/bin/sh
# First run: announce a session, print a quota reset a few seconds ahead, and
# fail. Resumed run: the same CLI session continues after the reset.
case " $* " in
  *" --resume "*)
    echo '{"type":"system","subtype":"init","session_id":"sess-quota"}'
    echo "resumed after quota"
    exit 0
    ;;
esac
echo '{"type":"system","subtype":"init","session_id":"sess-quota"}'
echo "partial work before the limit"
echo "Claude usage limit reached. Your limit will reset at $(date -u -v+5S +"%Y-%m-%dT%H:%M:%SZ")." >&2
exit 1
