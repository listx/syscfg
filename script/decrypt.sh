#!/usr/bin/env bash
# decrypt files painlessly

if [[ $1 == "outfile" ]]; then
	gpg2 -o "$(basename "$2" ".gpg")" -d "$2"
elif [[ $1 == "viewfile" ]]; then
	gpg2 -d "$2" | less
else
	echo >&2 "error: invalid mode \`$1'"
	exit 1
fi
