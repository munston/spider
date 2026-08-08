#!/usr/bin/env bash
set -euo pipefail

export PATH="$HOME/aws-host-deploy/bin:$HOME/aws-host-deploy/buttons/bin:$HOME/.ghcup/bin:$PATH"
export AWS_HOST_PROJECT_ROOT="$HOME/aws-host-deploy/aws-host/aws-host"
export AWS_HOST_CONFIG="$AWS_HOST_PROJECT_ROOT/aws-host.json"

AWS_HOST_CLI="$HOME/aws-host-deploy/bin/aws-host-cli"
TARGET_NODE="${SWIFTS_TARGET_NODE:?SWIFTS_TARGET_NODE is required}"
ACTION="${SWIFTS_CLEANUP_ACTION:?SWIFTS_CLEANUP_ACTION is required}"

test -x "$AWS_HOST_CLI" || { echo "missing aws-host-cli: $AWS_HOST_CLI"; exit 1; }

case "$ACTION" in
  stop-daemon)
    "$AWS_HOST_CLI" "stop-node-daemon $TARGET_NODE"
    ;;
  terminate-node)
    "$AWS_HOST_CLI" "terminate-node $TARGET_NODE"
    ;;
  *)
    echo "unknown SWIFTS_CLEANUP_ACTION: $ACTION"
    exit 2
    ;;
esac
