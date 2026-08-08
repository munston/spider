#!/usr/bin/env bash
source "$(dirname "$0")/common.sh"
require_tools
"$AWS_HOST_CLI" "deploy-controller-node $NEXT_NODE"
