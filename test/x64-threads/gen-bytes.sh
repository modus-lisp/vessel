#!/bin/sh
# Assemble stubs.s and print the Lisp form kernel/net/bare-threads-x64.lisp embeds:
# (defparameter *bt-x64-stub-hex* "...") -- the code bytes S+0 .. S+0x800, as hex.
set -e
cd "$(dirname "$0")"
t=$(mktemp -d)
as --64 -o "$t/s.o" stubs.s
objcopy -O binary -j .text "$t/s.o" "$t/s.bin"
printf '(defparameter *bt-x64-stub-hex*\n  "'
head -c 2048 "$t/s.bin" | od -An -v -tx1 | tr -d ' \n' | fold -w 96 | sed '2,$s/^/   /' | sed '$!s/$/\\/' | tr -d '\\' | awk 'NR>1{printf "\n"} {printf "%s", $0}'
printf '")\n'
rm -rf "$t"
