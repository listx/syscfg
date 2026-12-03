#!/usr/bin/env bash

if (( $# )); then
    exec "$@" #
fi

export PATH=~/.xmonad:$PATH
exec xmonad
