# Architecture

Fresh-as-of: @BASE@ (@DATE@)

kv has two pieces. The CLI (kv/cli.sh:7-18@@SHORT@) checks the command line
and calls the store. The store (kv/store.sh:19-33@@SHORT@) keeps every key in
one file, `data.txt`, in the current directory, as `key=value` lines, and
rewrites the whole file on each put.
