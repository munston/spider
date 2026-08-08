#!/usr/bin/env bash
source "$(dirname "$0")/common.sh"
require_tools
"$AWS_HOST_CLI" "remote-buttons-clean $NEXT_NODE $REMOTE_INSTALL"
