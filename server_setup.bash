#!/usr/bin/env bash

set -euo pipefail

if [ $# -ne 2 ]; then
    echo "Usage: ./server_setup.bash user@server-ip domain" >&2
    exit 1
fi

ssh "$1" DOMAIN="$2" bash -s <<'REMOTE'
set -euo pipefail

if [ "$(swapon --show --noheadings | wc -l)" -eq 0 ] && [ ! -e /swapfile ]; then
    echo "Creating 2 GB of swap"
    sudo fallocate -l 2G /swapfile
    sudo chmod 600 /swapfile
    sudo mkswap /swapfile
    sudo swapon /swapfile
    echo '/swapfile none swap sw 0 0' | sudo tee -a /etc/fstab > /dev/null
fi

if ! command -v docker > /dev/null; then
    echo "Installing Docker"
    curl -fsSL https://get.docker.com | sudo sh
fi
sudo systemctl enable --now docker
sudo usermod -aG docker "$USER"

if command -v crontab > /dev/null; then
    job="0 */12 * * * curl -fsS https://$DOMAIN/public/patches > /dev/null"
    { crontab -l 2> /dev/null | grep -vF "/public/patches" || true; echo "$job"; } | crontab -
else
    echo "crontab is not installed: the database keep-alive was not scheduled." >&2
fi

echo "Server is ready."
REMOTE
