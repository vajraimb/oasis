#!/bin/sh
# a turn that takes long enough to be cancelled by a short caller deadline,
# then finishes quickly when replayed from the queue
sleep 2
echo "paused-done $*"
