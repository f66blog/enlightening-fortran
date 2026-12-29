; stub16.asm - 16-bit real-mode part of every generated EXE.
;   finds (or starts) a DPMI host, enters 32-bit protected mode, loads the
;   flat image appended to the EXE and jumps to its offset 0.
; build: nasm -f bin stub16.asm -o stub16.bin
        bits 16
        cpu 386
        org 0
BUFSZ   equ 4096
        jmp near start
        db 0
; ---- patched by the compiler (offset 4) ----
imgoff  dd 0            ; file offset of 32-bit image
imgsize dd 0            ; bytes to load
memsize dd 0            ; bytes to allocate (image+bss+stack)
        dd BUFSZ

start:  push cs
        pop ds
        mov [psp],es
        mov [rmseg],ds
        cld
        mov si,81h              ; command tail
        mov di,cmdl
        movzx cx,byte [es:80h]
        jcxz .noc
.tail:  mov al,[es:si]
        inc si
        mov [di],al
        inc di
        loop .tail
.noc:   mov byte [di],0
        ; --- own path name from the environment block
        mov ax,[es:2Ch]
        mov es,ax
        mov [envseg],ax
        xor di,di
        xor al,al
.scan:  mov cx,-1
        repne scasb
        cmp byte [es:di],0
        jne .scan
        add di,3                ; second 0 and the count word
        mov si,path
        xor bx,bx               ; offset just behind last separator
        mov dx,si
.cpy:   mov al,[es:di]
        inc di
        mov [si],al
        inc si
        cmp al,'\'
        je .sep
        cmp al,':'
        jne .nsep
.sep:   mov dx,si
.nsep:  or al,al
        jnz .cpy
        mov [fnpos],dx
        push ds
        pop es
        mov cx,si
        mov si,path
        sub cx,si
        cmp cx,128
        jbe .pl
        mov cx,128
.pl:    mov di,prog
        rep movsb
        mov byte [di],0
        mov dx,path
        mov ax,3D00h
        int 21h
        mov si,m_open
        jc fail
        mov [handle],ax
        mov bx,ax
        mov ax,4200h
        mov dx,[imgoff]
        mov cx,[imgoff+2]
        int 21h
        ; --- DPMI host
        call detect
        jz have
        mov di,[fnpos]          ; 1. directory of the EXE
        call tryexec
        jz have
        mov di,path             ; 2. current directory
        call tryexec
        jz have
        call trypath            ; 3. PATH
        jz have
        mov si,m_nodpmi
        jmp fail
have:   call detect             ; reload BX, SI, ES:DI
        test bl,1               ; 32-bit programs supported?
        mov si,m_no32
        jz fail
        mov [entry],di
        mov [entry+2],es
        xor ax,ax
        or si,si
        jz .nopriv
        mov bx,si
        mov ah,48h
        int 21h
        mov si,m_mem
        jc fail
.nopriv mov es,ax
        mov ax,1
        call far [entry]
        mov si,m_enter
        jc fail

; ---- 16-bit protected mode from here ----
        mov cx,[memsize]
        mov bx,[memsize+2]
        mov ax,0501h
        int 31h
        mov si,m_mem
        jc fail
        mov [lin],cx
        mov [lin+2],bx
        xor ax,ax
        mov cx,2
        int 31h
        mov si,m_mem
        jc fail
        mov [csel],ax
        mov bx,ax
        mov ax,3
        int 31h
        add ax,bx
        mov [dsel],ax
        mov dx,cs
        and dl,3
        shl dl,5
        mov cx,0C09Ah           ; 32-bit code, readable
        or cl,dl
        mov bx,[csel]
        call setdesc
        mov cx,0C092h           ; 32-bit data, writable
        or cl,dl
        mov bx,[dsel]
        call setdesc
        ; --- load the image through the low buffer
        xor ebx,ebx             ; destination
.load:  mov ecx,[imgsize]
        jecxz .loaded
        cmp ecx,BUFSZ
        jbe .c1
        mov ecx,BUFSZ
.c1:    mov [chunk],ecx
        push ebx
        mov word [r_ax],3F00h
        mov [r_cx],cx
        mov word [r_dx],buf
        mov ax,[handle]
        mov [r_bx],ax
        call dos
        pop ebx
        test byte [r_fl],1
        mov si,m_read
        jnz fail
        mov ax,[r_ax]
        cmp ax,[chunk]
        jne fail
        mov ecx,[chunk]
        sub [imgsize],ecx
        mov esi,buf
        mov edi,ebx
        add ebx,ecx
        mov es,[dsel]
        a32 rep movsb
        jmp .load
.loaded:
        mov word [r_ax],3E00h
        mov ax,[handle]
        mov [r_bx],ax
        call dos
        mov es,[dsel]
        mov ax,ds
        mov [es:24],ax
        mov ax,[rmseg]
        mov [es:26],ax
        mov dword [es:28],buf
        mov dword [es:32],cmdl
        mov dword [es:36],prog
        mov eax,[memsize]
        movzx ecx,word [csel]
        mov dx,ds
        mov fs,dx
        mov dx,es
        mov ds,dx
        mov ss,dx
        mov esp,eax
        push ecx
        push dword 0
        o32 retf

setdesc:                        ; bx=selector cx=rights
        push dx
        mov ax,9
        int 31h
        mov cx,[lin+2]
        mov dx,[lin]
        mov ax,7
        int 31h
        mov cx,[memsize+2]
        mov dx,0FFFFh
        or cx,0Fh
        mov ax,8
        int 31h
        pop dx
        ret

dos:    push ds                 ; simulate real-mode INT 21h
        pop es
        mov ax,[rmseg]
        mov [r_ds],ax
        mov edi,regs
        mov ax,0300h
        mov bx,21h
        xor cx,cx
        int 31h
        ret

fail:   mov ah,2                ; works in both modes (no pointers)
.l:     lodsb
        or al,al
        jz .e
        mov dl,al
        push si
        int 21h
        pop si
        mov ah,2
        jmp .l
.e:     mov ax,4CFFh
        int 21h

detect: mov ax,1687h            ; ZF=1 if a host is present
        int 2Fh
        or ax,ax
        ret

tryexec:                        ; ds:di = where to put the host's name
        mov si,host
.c:     lodsb
        mov [di],al
        inc di
        or al,al
        jnz .c
        push ds
        pop es
        mov ax,[psp]
        mov [pb+8],ax
        mov [pb+12],ax
        mov [pb+4],ds
        mov dx,path
        mov bx,pb
        mov ax,4B00h
        int 21h
        push cs
        pop ds
        cld
        jc .no
        jmp detect
.no:    or al,1                 ; ZF=0
        ret

trypath:
        mov es,[envseg]
        xor di,di
.var:   cmp byte [es:di],0
        je .none
        cmp dword [es:di],'PATH'
        jne .skip
        cmp byte [es:di+4],'='
        je .found
.skip:  xor al,al
        mov cx,-1
        repne scasb
        jmp .var
.none:  or al,1
        ret
.found: add di,5
.dir:   mov si,path
.ch:    mov al,[es:di]
        or al,al
        jz .try
        inc di
        cmp al,';'
        je .try
        mov [si],al
        inc si
        cmp si,path+100
        jb .ch
.try:   cmp si,path
        je .next
        cmp byte [si-1],'\'
        je .ok
        mov byte [si],'\'
        inc si
.ok:    push di
        mov di,si
        call tryexec
        pop di
        jz .ret
        mov es,[envseg]
.next:  cmp byte [es:di],0
        jne .dir
        or al,1
.ret:   ret

host    db 'CWSDPMI.EXE',0
m_open  db 'Cannot open program file',13,10,0
m_nodpmi db 'DPMI host not found: put CWSDPMI.EXE beside this program or in PATH',13,10,0
m_no32  db 'DPMI host does not support 32-bit programs',13,10,0
m_mem   db 'Not enough memory',13,10,0
m_enter db 'Cannot enter protected mode',13,10,0
m_read  db 'Program file is damaged',13,10,0
tail    db 0,13
        align 4
pb      dw 0
pbt     dw tail,0
        dw 5Ch,0
        dw 6Ch,0
regs:   times 28 db 0
r_ax    equ regs+28
r_cx    equ regs+24
r_dx    equ regs+20
r_bx    equ regs+16
        dd 0
r_fl    dw 0
r_es    dw 0
r_ds    dw 0
        times 6 dw 0
stubend:
; ---- uninitialised, covered by MINALLOC ----
        absolute stubend
psp     resw 1
envseg  resw 1
rmseg   resw 1
handle  resw 1
fnpos   resw 1
entry   resd 1
lin     resd 1
chunk   resd 1
csel    resw 1
dsel    resw 1
path    resb 160
cmdl    resb 130
prog    resb 130
buf     resb BUFSZ
