; os.asm - services of the operating system for the library in lib/*.f90, included by rt32.asm
; The procedures sv_... are called like Fortran procedures: addresses of the arguments on the stack,
; the first one at [esp+4]; a string is an address and a length. File names end with a zero.
%ifdef WIN32
os_istty:                       ; eax=handle -> CF=1 if it is a console
        push eax
        api GetFileType
        cmp eax,2
        je .y
        clc
        ret
.y:     stc
        ret
os_write:                       ; eax=handle esi ecx -> CF on error
        push ecx
        push dword 0
        push dword nwr
        push ecx
        push esi
        push eax
        api WriteFile
        pop ecx
        cmp eax,1
        jb .r
        cmp [nwr],ecx
.r:     ret
os_read:                        ; eax=handle edi ecx -> eax=bytes
        mov dword [nwr],0
        push dword 0
        push dword nwr
        push ecx
        push edi
        push eax
        api ReadFile
        mov eax,[nwr]
        ret
os_seek:                        ; eax=handle ecx=distance edx=0 start, 1 current, 2 end -> eax
        push edx
        push dword 0
        push ecx
        push eax
        api SetFilePointer
        ret
os_close:
        push eax
        api CloseHandle
        ret
os_delete:                      ; esi=name
        push esi
        api DeleteFileA
        ret
os_trunc:
        push eax
        api SetEndOfFile
        ret
os_exist:                       ; esi=name -> CF=1 if there is no such file
        push esi
        api GetFileAttributesA
        cmp eax,-1
        je .no
        test al,16              ; a directory
        jnz .no
        clc
        ret
.no:    stc
        ret
os_open:                        ; esi=name eax=0 read 1 write 2 both edx=1 create -> eax=handle, CF
        push dword 0
        push dword 128
        add edx,edx
        jnz .c
        mov edx,3               ; OPEN_EXISTING, else CREATE_ALWAYS
.c:     push edx
        push dword 0
        push dword 3            ; others may read and write
        mov eax,[.acc+eax*4]
        push eax
        push esi
        api CreateFileA
        cmp eax,-1
        je .no
        clc
        ret
.no:    stc
        ret
.acc    dd 80000000h,40000000h,0C0000000h
%else
os_istty:
        push ebx
        mov ebx,eax
        mov ax,4400h
        int 21h
        pop ebx
        jc .n
        test dl,80h
        jz .n
        stc
        ret
.n:     clc
        ret
dos:    ; ax=function; r_bx, r_cx, r_dx are set, DS:DX may point to the buffer -> eax, CF
        mov [r_ax],eax
        mov ax,[h_rseg]
        mov [r_ds],ax
        push ebx
        push esi
        push edi
        mov ebx,21h
        call rmint
        pop edi
        pop esi
        pop ebx
        movzx eax,word [r_ax]
        bt word [r_fl],0
        ret
dosname:                        ; esi=name -> buffer
        push esi
        push es
        push fs
        pop es
        mov edi,[h_buf]
        mov [r_dx],edi
.l:     lodsb
        stosb
        or al,al
        jnz .l
        pop es
        pop esi
        ret
os_write:
        mov [r_bx],eax
.l:     jecxz .ok
        mov edx,4096
        cmp edx,ecx
        jbe .a
        mov edx,ecx
.a:     push ecx
        push edx
        push es
        push fs
        pop es
        mov edi,[h_buf]
        mov [r_dx],edi
        mov ecx,edx
        mov [r_cx],ecx
        rep movsb
        pop es
        mov eax,4000h
        call dos
        pop edx
        pop ecx
        jc .r
        cmp eax,edx
        jb .r
        sub ecx,edx
        jmp .l
.ok:    clc
.r:     ret
os_read:                        ; at most 4096 bytes
        mov [r_bx],eax
        mov [r_cx],ecx
        mov eax,[h_buf]
        mov [r_dx],eax
        mov eax,3F00h
        call dos
        jnc .ok
        xor eax,eax
.ok:    push esi
        push ds
        push fs
        pop ds
        mov esi,[es:h_buf]
        mov ecx,eax
        rep movsb
        pop ds
        pop esi
        ret
os_seek:
        mov [r_bx],eax
        mov [r_dx],ecx
        shr ecx,16
        mov [r_cx],ecx
        lea eax,[edx+4200h]
        call dos
        push eax
        mov eax,[r_dx]
        shl eax,16
        or eax,[esp]
        add esp,4
        ret
os_close:
        mov [r_bx],eax
        mov eax,3E00h
        jmp dos
os_delete:
        call dosname
        mov eax,4100h
        jmp dos
os_trunc:
        mov [r_bx],eax
        mov dword [r_cx],0
        mov eax,4000h
        jmp dos
os_exist:
        call dosname
        mov eax,4300h
        call dos
        jc .r
        bt dword [r_cx],4       ; a directory
.r:     ret
os_open:
        push eax
        push edx
        call dosname
        pop edx
        pop eax
        or edx,edx
        jnz .c
        or eax,3D00h
        jmp dos
.c:     mov dword [r_cx],0
        mov eax,3C00h
        jmp dos
%endif

sv_write:                       ; (handle, string) -> eax bytes
        mov eax,[esp+4]
        mov eax,[eax]
        mov esi,[esp+8]
        mov ecx,[esp+12]
        call os_write
        mov eax,[esp+12]
        jnc .r
        xor eax,eax
.r:     ret
sv_read:                        ; (handle, string) -> eax bytes
        mov eax,[esp+4]
        mov eax,[eax]
        mov edi,[esp+8]
        mov ecx,[esp+12]
        cmp ecx,4096
        jbe os_read
        mov ecx,4096
        jmp os_read
sv_seek:                        ; (handle, distance, whence) -> eax
        mov eax,[esp+4]
        mov eax,[eax]
        mov ecx,[esp+8]
        mov ecx,[ecx]
        mov edx,[esp+12]
        mov edx,[edx]
        jmp os_seek
sv_open:                        ; (name, mode, create) -> eax handle or -1
        mov esi,[esp+4]
        mov eax,[esp+12]
        mov eax,[eax]
        mov edx,[esp+16]
        mov edx,[edx]
        call os_open
        jnc .r
        or eax,-1
.r:     ret
sv_close:
        mov eax,[esp+4]
        mov eax,[eax]
        jmp os_close
sv_delete:
        mov esi,[esp+4]
        jmp os_delete
sv_exists:                      ; (name) -> eax 0 or 1
        mov esi,[esp+4]
        call os_exist
        sbb eax,eax
        inc eax
        ret
sv_truncate:
        mov eax,[esp+4]
        mov eax,[eax]
        jmp os_trunc
sv_terminal:                    ; (handle) -> eax 0 or 1
        mov eax,[esp+4]
        mov eax,[eax]
        call os_istty
        sbb eax,eax
        neg eax
        ret
sv_standard:                    ; (0 input 1 output 2 error) -> eax handle
        mov eax,[esp+4]
        mov eax,[eax]
%ifdef WIN32
        neg eax
        sub eax,10
        push eax
        api GetStdHandle
%endif
        ret
sv_exit:                        ; (code): files are closed already
        mov eax,[esp+4]
        mov eax,[eax]
        jmp quit
sv_address:                     ; (pointer to a scalar, address)
        mov eax,[esp+4]
        mov ecx,[esp+8]
        mov ecx,[ecx]
        mov [eax],ecx
        ret
sv_text:                        ; (pointer to a string, address, length); a string argument is two words
        mov eax,[esp+4]
        mov ecx,[esp+12]
        mov ecx,[ecx]
        mov [eax],ecx
        mov ecx,[esp+16]
        mov ecx,[ecx]
        mov [eax+4],ecx
        ret
; big numbers: digits to the base 2**32
sv_multiply:                    ; (d, n, m, a): d = d * m + a -> eax the next digit
        mov edi,[esp+4]
        mov ecx,[esp+8]
        mov ecx,[ecx]
        mov ebx,[esp+12]
        mov ebx,[ebx]
        mov esi,[esp+16]
        mov esi,[esi]
.l:     mov eax,[edi]
        mul ebx
        add eax,esi
        adc edx,0
        mov [edi],eax
        mov esi,edx
        add edi,4
        dec ecx
        jnz .l
        mov eax,esi
        ret
sv_divide:                      ; (d, n, m): d = d / m -> eax the remainder
        mov edi,[esp+4]
        mov ecx,[esp+8]
        mov ecx,[ecx]
        mov ebx,[esp+12]
        mov ebx,[ebx]
        xor edx,edx
.l:     mov eax,[edi+ecx*4-4]
        div ebx
        mov [edi+ecx*4-4],eax
        dec ecx
        jnz .l
        mov eax,edx
        ret
; storage and objects
sv_getmem:                      ; (bytes) -> eax address or 0
        mov eax,[esp+4]
        mov eax,[eax]
        jmp malloc
sv_freemem:
        mov eax,[esp+4]
        mov eax,[eax]
        jmp mfree
sv_move:                        ; (to, from, bytes): no overlap
        mov edi,[esp+4]
        mov edi,[edi]
        mov esi,[esp+8]
        mov esi,[esi]
        mov ecx,[esp+12]
        mov ecx,[ecx]
moveup: mov edx,ecx
        shr ecx,2
        rep movsd
        mov ecx,edx
        and ecx,3
        rep movsb
        ret
sv_clear:                       ; (to, bytes)
        mov edi,[esp+4]
        mov edi,[edi]
        mov ecx,[esp+8]
        mov ecx,[ecx]
        xor eax,eax
        mov edx,ecx
        shr ecx,2
        rep stosd
        mov ecx,edx
        and ecx,3
        rep stosb
        ret
sv_call:                        ; (procedure, object): both are addresses
        mov eax,[esp+4]
        mov eax,[eax]
        mov ecx,[esp+8]
        push dword [ecx]
        call eax
        add esp,4
        ret
sv_elements:                    ; (to, from, n, size, stride to, stride from)
        push ebp
        mov edi,[esp+8]
        mov edi,[edi]
        mov esi,[esp+12]
        mov esi,[esi]
        mov ebx,[esp+16]
        mov ebx,[ebx]
        mov ebp,[esp+20]
        mov ebp,[ebp]
        mov edx,[esp+24]
        mov edx,[edx]
        mov ecx,[esp+28]
        mov ecx,[ecx]
        or ebx,ebx
        jle .r
        cmp ebp,4
        je .four
        cmp ebp,8
        je .eight
.l:     push ecx
        push esi
        push edi
        mov ecx,ebp
        rep movsb
        pop edi
        pop esi
        pop ecx
        add esi,ecx
        add edi,edx
        dec ebx
        jnz .l
        jmp .r
.four:  mov eax,[esi]
        mov [edi],eax
        add esi,ecx
        add edi,edx
        dec ebx
        jnz .four
        jmp .r
.eight: mov eax,[esi]
        mov ebp,[esi+4]
        mov [edi],eax
        mov [edi+4],ebp
        add esi,ecx
        add edi,edx
        dec ebx
        jnz .eight
.r:     pop ebp
        ret
sv_words:
sv_ints:                        ; (pointer to an array, address, n): both have 4 bytes here
        mov eax,[esp+4]
        mov ecx,[esp+8]
        mov ecx,[ecx]
        mov [eax],ecx
        sub ecx,4
        mov [eax+4],ecx
        mov dword [eax+8],1
        mov ecx,[esp+12]
        mov ecx,[ecx]
        mov [eax+12],ecx
        mov dword [eax+16],4
        ret
sv_mark:                        ; (address) see rt_pcheck
        mov edx,[esp+4]
        mov edx,[edx]
        mov ecx,edx
        xor ecx,PMARK
        mov [edx-4],ecx
        ret
sv_same:
        mov eax,[esp+4]
        ret
sv_linux:
        xor eax,eax
        ret
sv_syscall:                     ; only for Linux
        mov eax,-38
        cdq
        ret
sv_frame:                       ; (info): integer(4) info(9), see os_frame in lib/r_io.f90
        mov eax,[esp+4]
        mov ecx,[tbtable]
        mov [eax+8],ecx
        mov ecx,[tb_pc]
        mov [eax+4],ecx
        jecxz .own
        mov ecx,[tb_bp]         ; after a crash
        mov [eax],ecx
        mov ecx,[tb_sp]
        mov [eax+20],ecx
        jmp .stack
.own:   mov [eax],ebp           ; that of the procedure that calls this one
        mov [eax+20],esp
.stack:
%ifdef WIN32
        mov ecx,[fs:8]          ; the stack of this thread: StackLimit and StackBase
        mov [eax+12],ecx
        mov ecx,[fs:4]
        mov [eax+16],ecx
%else
        mov ecx,[h_mem]         ; behind the bss
        mov [eax+12],ecx
        mov ecx,[stacktop]
        mov [eax+16],ecx
%endif
sv_traceback:
        ret
sv_command:                     ; (pointer to a string): the command line with the program name
        mov eax,[args]
        or eax,eax
        jnz .s
%ifdef WIN32
        api GetCommandLineA
        mov [args],eax
%else
        mov eax,300
        call malloc
        or eax,eax
        jz nomem
        mov [args],eax
        mov edi,eax
        mov esi,[h_prog]
.p:     mov al,[fs:esi]
        inc esi
        stosb
        or al,al
        jnz .p
        mov byte [edi-1],' '
        mov esi,[h_cmd]
.t:     mov al,[fs:esi]
        inc esi
        stosb
        or al,al
        jnz .t
%endif
.s:     mov esi,[args]
        call strlen
        mov eax,[esp+4]
        mov [eax],esi
        mov [eax+4],ecx
        ret
nomem:  mov eax,2
        xor ecx,ecx
        jmp rt_error
strlen: ; esi -> ecx
        xor ecx,ecx
.l:     cmp byte [esi+ecx],0
        je .r
        inc ecx
        jmp .l
.r:     ret
