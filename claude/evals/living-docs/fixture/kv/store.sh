#!/bin/sh
# The store keeps every key in data.txt, as key=value lines.

DATA=data.txt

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
	touch "$DATA"
	awk -v k="$k" 'index($0, k "=") != 1' "$DATA" > "$DATA.tmp"
	printf '%s=%s\n' "$k" "$3" >> "$DATA.tmp"
	mv "$DATA.tmp" "$DATA"
}

get() {
	k=$(ns_key "$1" "$2")
	if [ -f "$DATA" ]; then
		awk -v k="$k" 'index($0, k "=") == 1 { print substr($0, length(k) + 2) }' "$DATA"
	fi
}
