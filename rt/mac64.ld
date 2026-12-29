SECTIONS { . = 0; .text : { *(.text) *(.text.*) *(.rodata*) . = ALIGN(16); } /DISCARD/ : { *(.comment) *(.note*) *(.eh_frame) } }
