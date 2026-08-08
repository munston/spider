#!/usr/bin/env bash
set -euo pipefail

if [ -f "$HOME/.ghcup/env" ]; then
  . "$HOME/.ghcup/env"
fi

export PATH="$HOME/.ghcup/bin:$PATH"
export TMPDIR="$HOME/aws-host-tmp"

root="$HOME/aws-host-deploy/aws-host/aws-host"
bin="$HOME/aws-host-deploy/bin"
log="$HOME/aws-host-deploy/aws-host/daemon.log"
pid_file="$HOME/aws-host-deploy/daemon.pid"
config_file="$HOME/aws-host-deploy/daemon.config"
port="${AWS_HOST_DAEMON_PORT:-4000}"

mkdir -p "$bin" "$TMPDIR"
cd "$root"

cabal v2-install exe:daemon-transport-verification --install-method=copy --installdir="$bin" --overwrite-policy=always
if [ -f "$pid_file" ] && kill -0 "$(cat "$pid_file")" >/dev/null 2>&1; then
  kill "$(cat "$pid_file")" || true
fi
pgrep -f "$bin/daemon-transport-verification$" | xargs -r kill >/dev/null 2>&1 || true
printf '%s\n' "TcpServer {tcpPort = $port}" > "$config_file"
nohup "$bin/daemon-transport-verification" < "$config_file" > "$log" 2>&1 &
echo "$!" > "$pid_file"

echo "remote install complete: $bin/daemon-transport-verification"
echo "daemon pid: $(cat "$pid_file")"
echo "daemon pid file: $pid_file"
echo "daemon log: $log"
