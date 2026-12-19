SECTIONS { . = 0; .text : { tramp.o(.text) *(.text*) *(.rodata*) } /DISCARD/ : { *(.comment) *(.note*) *(.eh_frame*) } }
