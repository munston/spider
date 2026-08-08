#!/usr/bin/env bash
set -euo pipefail

export PATH="$HOME/aws-host-deploy/bin:$HOME/aws-host-deploy/buttons/bin:$HOME/.ghcup/bin:$PATH"
export AWS_HOST_PROJECT_ROOT="$HOME/aws-host-deploy/aws-host/aws-host"
export AWS_HOST_CONFIG="$AWS_HOST_PROJECT_ROOT/aws-host.json"

AWS_HOST_CLI="$HOME/aws-host-deploy/bin/aws-host-cli"
PARENT_NODE="${SWIFTS_PARENT_NODE:?SWIFTS_PARENT_NODE is required}"
NEXT_NODE="${SWIFTS_NEXT_NODE:?SWIFTS_NEXT_NODE is required}"
REMOTE_CREATE_NEXT="$AWS_HOST_PROJECT_ROOT/button-bundles/remote-create-next"

test -x "$AWS_HOST_CLI" || { echo "missing aws-host-cli: $AWS_HOST_CLI"; exit 1; }

"$AWS_HOST_CLI" "remote-buttons-env $PARENT_NODE $REMOTE_CREATE_NEXT SWIFTS_NEXT_NODE=$NEXT_NODE"
