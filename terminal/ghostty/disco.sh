#!/bin/sh
# Cycles normal -> light disco -> dark disco by rewriting the optional `shader` include, then reloads every Ghostty window.

cd "$(dirname "$0")" || exit
case $(cat shader 2>/dev/null) in
  *disco-dark.glsl) rm -f shader ;;
  *disco.glsl) echo 'custom-shader = disco-dark.glsl' > shader ;;
  *) echo 'custom-shader = disco.glsl' > shader ;;
esac
pkill -USR2 -x ghostty
