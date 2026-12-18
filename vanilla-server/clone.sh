#!/bin/sh
# Download the vanilla server jar and extract its data folder into vanilla-server/.
set -eu
version=26.3

cd "$(dirname "$0")"
url=$(curl -fsS https://piston-meta.mojang.com/mc/game/version_manifest_v2.json |
    jq -r --arg v "$version" '.versions[] | select(.id == $v) | .url' |
    xargs curl -fsS | jq -r '.downloads.server.url')
curl -fsSL -o server.jar.new "$url"

rm -rf outer vanilla
mv server.jar.new server.jar
unzip -q server.jar 'META-INF/versions/*' -d outer
unzip -q outer/META-INF/versions/*/*.jar 'data/minecraft/*' -d vanilla

java -DbundlerMainClass=net.minecraft.data.Main -jar server.jar --reports