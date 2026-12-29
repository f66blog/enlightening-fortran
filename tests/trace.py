# trace.py - finds errors of m_wasm: runs the x64 program behind a WebAssembly module in an emulator (pip install unicorn)
# and compares every store with the one of the module.
#   enfor -wasm -trace prog.f90 -o prog.wasm; node trace.js prog.wasm > prog.trace; python3 trace.py prog.trace
import struct, sys
from unicorn import *
from unicorn.x86_const import *
raw = open('trace.img', 'rb').read()
base, nc, pre_at, npre, data_at, nd, stack = struct.unpack('<7i', raw[:28])
code, pre, dat = raw[28:28+nc], raw[28+nc:28+nc+npre], raw[28+nc+npre:28+nc+npre+nd]
u = Uc(UC_ARCH_X86, UC_MODE_64)
u.mem_map(0, 1 << 30)
u.mem_write(base, code); u.mem_write(pre_at, pre); u.mem_write(data_at, dat)
lines = open(sys.argv[1])
state = {'n': 0, 'old': [], 'pending': None}
def wasm():
    for l in lines:
        t = l.split()
        if t and t[0] in ('S', 'C'): return [t[0]] + [int(v, 0) for v in t[1:]]
    return None
REGS = dict(rax=UC_X86_REG_RAX, rcx=UC_X86_REG_RCX, rdx=UC_X86_REG_RDX, rbx=UC_X86_REG_RBX, rsp=UC_X86_REG_RSP, rbp=UC_X86_REG_RBP,
  rsi=UC_X86_REG_RSI, rdi=UC_X86_REG_RDI, r8=UC_X86_REG_R8, r9=UC_X86_REG_R9, r10=UC_X86_REG_R10, r11=UC_X86_REG_R11,
  r12=UC_X86_REG_R12, r13=UC_X86_REG_R13, r14=UC_X86_REG_R14, r15=UC_X86_REG_R15)
def stop(why):
    print(why)
    for o in state['old'][-12:]: print('   store %06x: [%x] = %x' % o)
    print('  ', ' '.join('%s=%x' % (k, u.reg_read(v)) for k, v in REGS.items()))
    u.emu_stop()
want = None
def store(uc, access, address, size, value, data):
    global want
    ip = uc.reg_read(UC_X86_REG_RIP)
    value &= (1 << 8 * min(size, 8)) - 1
    op = uc.mem_read(ip, 4)
    if op[0] == 0xE8 or (op[0] == 0xFF and (op[1] >> 3) & 7 == 2) or op[:2] in (b'\xf3\xa4', b'\xf3\xa5', b'\xf3\xab', b'\xf3\xaa') \
       or op[:3] in (b'\xf3\x48\xa5', b'\xf3\x48\xab') or op[0] == 0xAB or op[:2] == b'\x48\xab': return
    if want is None: want = wasm()
    if want is None: return stop('the module ended at %x' % ip)
    if want[0] == 'C' or want[1] != ip:                          # a store that is left out: registers of the caller, results nobody needs
        state['skipped'] = state.get('skipped', 0) + 1
        if state['skipped'] > 40: stop('different way: x64 at %x, module: %s' % (ip, want if want[0] == 'C' else '%x' % want[1]))
        return
    state['skipped'] = 0
    state['n'] += 1
    w = want
    want = None
    if size > 8: return
    if w[2] != address: return stop('store %d at %x: place %x, module %x' % (state['n'], ip, address, w[2]))
    push = op[0] & 0xF8 == 0x50 or (op[0] & 0xF0 == 0x40 and op[1] & 0xF8 == 0x50)      # may be garbage
    if w[3] != value and not base <= value < base + nc and not push:
        return stop('store %d at %x to [%x]: %x, module %x' % (state['n'], ip, address, value, w[3]))
    state['old'].append((ip, address, value))
def syscall(uc, data):
    global want
    if want is None: want = wasm()
    if want is None or want[1] == 231: return u.emu_stop()
    if want[0] != 'C': return stop('system call, module stores at %x' % want[1])
    r = want[1:]
    want = None
    if len(r) > 4: u.mem_write(r[3], bytes.fromhex('%x' % r[4])[1:]); r = r[:3] + r[5:]
    uc.reg_write(UC_X86_REG_RAX, r[-1] & (2**64 - 1))
    n = uc.reg_read(UC_X86_REG_RAX)
u.hook_add(UC_HOOK_MEM_WRITE, store)
u.hook_add(UC_HOOK_INSN, syscall, None, 1, 0, UC_X86_INS_SYSCALL)
args = bytes.fromhex(next(lines).split()[1])
u.mem_write(stack, args)
u.reg_write(UC_X86_REG_RSP, stack)
try: u.emu_start(base, 0, count=int(sys.argv[2]) if len(sys.argv) > 2 else 0)
except UcError as e: stop('emulator: %s at %x' % (e, u.reg_read(UC_X86_REG_RIP)))
print(state['n'], 'stores compared')
