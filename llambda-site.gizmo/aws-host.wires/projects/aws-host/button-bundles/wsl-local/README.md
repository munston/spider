# WSL Local Bundle

This bundle prepares a Linux-shaped local toolchain under WSL while keeping the existing Windows path intact.

Run from Windows:

```bat
run.bat
```

Clean skip markers:

```bat
clean.bat
```

Stages:

1. `01-check-wsl.button` checks that WSL can run basic Linux tools.
2. `02-install-ghcup.button` installs or updates ghcup, GHC, and Cabal inside WSL.
3. `03-build-buttons.button` builds a Linux `buttons` executable into `buttons/bin-wsl/buttons`.
4. `04-build-aws-host-cli.button` builds a Linux `aws-host-cli` into `aws-host/bin-wsl/aws-host-cli`.
5. `05-build-swifts.button` builds a Linux `swifts` executable into `swifts/bin-wsl/swifts`.

The WSL build of SWIFTS invokes `buttons/bin-wsl/buttons` directly through `sh`, rather than shelling back through PowerShell. This makes the local WSL path match the remote Linux path more closely.

The bundle still starts from Windows `buttons.exe` so the user has the same one-push entry point while WSL is being prepared.
