set -e
CF="-O2 -msse2 -mno-sse3 -mno-ssse3 -mno-avx -ffreestanding -fno-asynchronous-unwind-tables -fno-unwind-tables -mno-red-zone -fno-stack-protector -fPIC -fno-plt -nostdlib"
gcc $CF -c conv.c -o conv.o
gcc -c tramp.S -o tramp.o
ld -T flat.ld -nostdlib -o blob.elf tramp.o conv.o
objdump -h blob.elf | grep -E 'data|bss' && { echo "unexpected data/bss"; exit 1; } || true
objdump -r conv.o | grep -v -E 'R_X86_64_(PC32|PLT32)|^$|RELOCATION|OFFSET|file format' && echo "^ relocations to check" || true
objcopy -O binary -j .text blob.elf blob.bin
ls -la blob.bin
