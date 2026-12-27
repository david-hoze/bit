#!/usr/bin/env bash
# An SSH server for ssh-remote.test, on this computer, with its own keys.
# Usage: ssh-server.sh start|stop <folder>
#
# "start" writes <folder>/env. Source it, and `ssh bit-test-host` gets there;
# bit-test-stopped is a computer where no server answers. The user's own SSH
# settings and keys are not used.

set -eu

DIR="$(cd "$2" && pwd)"

case "$1" in
start)
    SSHD="$(PATH="$PATH:/usr/sbin" command -v sshd)"
    SSH="$(command -v ssh)"
    ssh-keygen -q -t ed25519 -N '' -f "$DIR/host_key"
    ssh-keygen -q -t ed25519 -N '' -f "$DIR/user_key"

    # A session gets this shell's PATH (for bit) and test settings
    for attempt in 1 2 3 4 5 6 7 8 9 10; do
        PORT=$((20000 + RANDOM % 20000))
        cat > "$DIR/sshd_config" <<CONFIG
ListenAddress 127.0.0.1:$PORT
HostKey $DIR/host_key
AuthorizedKeysFile $DIR/user_key.pub
PidFile $DIR/sshd.pid
StrictModes no
UsePAM no
PasswordAuthentication no
MaxStartups 100
Subsystem sftp internal-sftp
SetEnv "PATH=$PATH" "GIT_CONFIG_GLOBAL=${GIT_CONFIG_GLOBAL:-$HOME/.gitconfig}" "BIT_CEILING_DIRECTORIES=${BIT_CEILING_DIRECTORIES:-}"
CONFIG
        if "$SSHD" -f "$DIR/sshd_config" -E "$DIR/sshd.log"; then break; fi
        [ "$attempt" = 10 ] && { cat "$DIR/sshd.log" >&2; exit 1; }
    done

    cat > "$DIR/ssh_config" <<CONFIG
Host bit-test-host
    Port $PORT
Host bit-test-stopped
    Port 1
Host *
    HostName 127.0.0.1
    IdentityFile $DIR/user_key
    IdentitiesOnly yes
    UserKnownHostsFile $DIR/known_hosts
    StrictHostKeyChecking accept-new
    LogLevel ERROR
CONFIG
    # bit, git and rclone all run the ssh they find in the PATH
    mkdir -p "$DIR/bin"
    printf '#!/bin/sh\nexec "%s" -F "%s" "$@"\n' "$SSH" "$DIR/ssh_config" > "$DIR/bin/ssh"
    chmod +x "$DIR/bin/ssh"
    printf 'export PATH="%s:$PATH"\n' "$DIR/bin" > "$DIR/env"
    ;;
stop)
    if [ -f "$DIR/sshd.pid" ]; then kill "$(cat "$DIR/sshd.pid")"; fi
    ;;
esac
