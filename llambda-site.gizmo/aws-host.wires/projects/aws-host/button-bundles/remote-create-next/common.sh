#!/usr/bin/env bash
set -euo pipefail

export PATH="$HOME/aws-host-deploy/bin:$HOME/aws-host-deploy/buttons/bin:$HOME/.ghcup/bin:$PATH"
export AWS_HOST_PROJECT_ROOT="$HOME/aws-host-deploy/aws-host/aws-host"
export BUTTONS_PROJECT_ROOT="$HOME/aws-host-deploy/buttons-src/buttons"
export AWS_HOST_CONFIG="$AWS_HOST_PROJECT_ROOT/aws-host.json"
export AWS_HOST_INSTANCE_TYPE="${AWS_HOST_INSTANCE_TYPE:-t3.small}"
export AWS_HOST_ROOT_GB="${AWS_HOST_ROOT_GB:-30}"

NEXT_NODE="${SWIFTS_NEXT_NODE:-swifts-next}"
export AWS_HOST_KEY_NAME="${AWS_HOST_KEY_NAME:-${NEXT_NODE}-key}"
REMOTE_INSTALL="$AWS_HOST_PROJECT_ROOT/button-bundles/remote-install"
AWS_HOST_CLI="$HOME/aws-host-deploy/bin/aws-host-cli"
BUTTONS="$HOME/aws-host-deploy/buttons/bin/buttons"

require_tools() {
  test -x "$AWS_HOST_CLI" || { echo "missing aws-host-cli: $AWS_HOST_CLI"; exit 1; }
  test -x "$BUTTONS" || { echo "missing buttons: $BUTTONS"; exit 1; }
}
