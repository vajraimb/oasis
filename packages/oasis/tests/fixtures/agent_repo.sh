#!/bin/sh
echo "cwd=$(pwd)"
echo "repo_env=${OASIS_REPO_FLAG:-}"
if [ -f .oasis-setup ]; then
  echo "setup=$(cat .oasis-setup)"
else
  echo "setup=missing"
fi
echo "args: $@"
