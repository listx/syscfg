#!/bin/sh
# The store keeps each key in its own file, under data/.

DATA=data

ns_key() {
	printf '%s/%s\n' "$1" "$2"
}

check_key() {
	case $1 in
	*/*)
		echo "key must not contain '/': $1" >&2
		exit 1
		;;
	esac
}

put() {
	check_key "$2"
	k=$(ns_key "$1" "$2")
	mkdir -p "$DATA/$1"
	printf '%s\n' "$3" > "$DATA/$k"
}

get() {
	k=$(ns_key "$1" "$2")
	if [ -f "$DATA/$k" ]; then
		cat "$DATA/$k"
	fi
}
