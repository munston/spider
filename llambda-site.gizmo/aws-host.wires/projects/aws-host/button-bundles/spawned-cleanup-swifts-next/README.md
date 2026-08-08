# Spawned Cleanup: swifts-next

This bundle asks the `demo` controller node to clean up the remotely registered `swifts-next` node.

Stages:

1. stop the daemon on `swifts-next`
2. terminate the `swifts-next` EC2 instance and remove it from `demo`'s remote aws-host registry

This is intentionally separate from deployment and spawn bundles because the second stage is destructive.
