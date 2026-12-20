# String allocation benchmark

Run from this directory with a Linux x86-64 Klassic build. The input is a
JSON string containing 16,000 ASCII characters, two quotes and a newline.
The first two programs reconstruct the entire file one character at a
time, check equality and print the length. The third parses the JSON
and serializes the resulting value.

```sh
python3 -c 'import json; print(json.dumps("a" * 16000))' > input.json
for name in concat append roundtrip; do
  klassic build "$name.kl" --gc-log -o "$name"
  "./$name" > "$name.out" 2> "$name.log"
  tr ' ' '\n' < "$name.log" | grep -E '^(allocated_bytes|promoted_bytes|collections)='
done
cmp input.json roundtrip.out
```

One Linux x86-64 run under WSL with the default 192 MiB heap:

| Program | Bytes allocated | Bytes promoted | Collections |
| --- | ---: | ---: | ---: |
| `concat.kl` | 258,464,848 | 16,048 | 8 |
| `append.kl` | 4,319,232 | 0 | 0 |
| `roundtrip.kl` | 9,362,560 | 0 | 0 |

These are cumulative GC counters, not peak memory or elapsed time.
The loop replacing an immutable string allows previous values to be
collected, but still copies every prefix. The mutable builder groups
fragments before combining them. The JSON parser appends whole spans
between escapes. In the previous recursive parser each caller retained
its earlier prefix until the innermost call returned. With that parser
the same document exhausted the default Old semispace.
