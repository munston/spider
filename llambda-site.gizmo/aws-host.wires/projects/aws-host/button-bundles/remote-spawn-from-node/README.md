# Remote Spawn From Node

This bundle runs on an already-prepared controller node, such as `demo`.

It asks one of that controller's registered child nodes to run its own `remote-create-next` bundle, so the chain can progress from:

```text
demo -> swifts-next -> swifts-web-2
```

Required environment:

```sh
SWIFTS_PARENT_NODE=swifts-next
SWIFTS_NEXT_NODE=swifts-web-2
```

The bundle does not hard-code the parent or child names. It expects the invoking orchestration layer to provide them.
