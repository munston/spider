# Remote Node Cleanup

This bundle runs on a controller node and performs one explicit cleanup action against a node in that controller's aws-host registry.

Required environment:

```sh
SWIFTS_TARGET_NODE=swifts-next
SWIFTS_CLEANUP_ACTION=stop-daemon
```

or:

```sh
SWIFTS_TARGET_NODE=swifts-next
SWIFTS_CLEANUP_ACTION=terminate-node
```

Supported actions:

- `stop-daemon`
- `terminate-node`

`terminate-node` is destructive.
