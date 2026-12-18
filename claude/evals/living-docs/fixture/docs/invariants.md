# Invariants and sharp edges

Fresh-as-of: @BASE@ (@DATE@)

- A key never contains `/`, because the store joins a namespace and a key
  with `/` to make the key that it stores (kv/store.sh:6-8@@SHORT@). `put`
  enforces this by calling `check_key` (kv/store.sh:10-17@@SHORT@,
  kv/store.sh:20@@SHORT@). Unchecked: no test.
