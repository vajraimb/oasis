#!/bin/sh
# Fake Claude Code turn that exercises the permission hook: it calls the
# gateway's MCP oasis_approve tool and prints the allow/deny decision.
PORT="${OASIS_TEST_PORT:-}"
THREAD="${OASIS_TEST_THREAD:-}"
if [ -z "$PORT" ] || [ -z "$THREAD" ]; then
  echo "approval fixture needs OASIS_TEST_PORT and OASIS_TEST_THREAD"
  exit 1
fi
curl -sS --max-time 20 -X POST "http://127.0.0.1:$PORT/mcp" \
  -H "Content-Type: application/json" \
  -H "X-Oasis-Thread: $THREAD" \
  -H "X-Oasis-Agent: claude_approval" \
  --data '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"oasis_approve","arguments":{"tool_name":"Bash","input":{"command":"echo hi"}}}}'
