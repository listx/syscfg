#!/bin/sh
# kv: a key-value store, with keys grouped into namespaces.

# shellcheck disable=SC1091
. "$(dirname "$0")/store.sh"

if [ $# -lt 3 ]; then
	echo "usage: kv put|get NAMSPACE KEY [VALUE]" >&2
	exit 2
fi
case $1 in
put) put "$2" "$3" "$4" ;;
get) get "$2" "$3" ;;
*)
	echo "kv: unknown command: $1" >&2
	exit 2
	;;
esac
