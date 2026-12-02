#!/usr/bin/env bash
# Update Flame on the server: pull the latest code, rebuild the image and restart the container.
# Run it from anywhere:  ./deploy_flame.sh        (to log out afterwards:  ./deploy_flame.sh && logout)
set -euo pipefail

cd "$(dirname "$0")"                     # the folder with docker-compose.yml and .env

if [ ! -f .env ]; then
  echo "No .env file here. Create it first:  cp .env.example .env  and edit it." >&2
  exit 1
fi

echo "== Pulling the latest code"
git pull

echo "== Building the image"
docker compose -f docker-compose.yml --env-file .env build

echo "== Restarting Flame"
docker compose -f docker-compose.yml --env-file .env up -d

echo "== Status"
docker compose ps
