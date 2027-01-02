# Runs a program made with "enfor -esp32s31" on a simulated processor: only the memory and the few devices that the program
# needs are there, every other address is an error. It is no proof for the real chip (clocks, USB, protection of the memory
# are not simulated), but it finds addresses of the ESP32-P4 that were forgotten.
#   pip install unicorn
#   python3 s31sim.py program [< input]
import ctypes, os, struct, sys, time
from unicorn import *
from unicorn.riscv_const import *

data = open(sys.argv[1], 'rb').read()
entry, table = struct.unpack_from('<II', data, 24)
count = struct.unpack_from('<H', data, 44)[0]
inside, beyond = ctypes.create_string_buffer(0x80000 + 4096), ctypes.create_string_buffer(0x1000000 + 4096)
def processor():
    '''both see the same memory'''
    c = Uc(UC_ARCH_RISCV, UC_MODE_RISCV32)
    c.mem_map_ptr(0x2F000000, 0x80000, UC_PROT_ALL, ctypes.addressof(inside) + 4095 & ~4095)
    c.mem_map_ptr(0x50000000, 0x1000000, UC_PROT_NONE, ctypes.addressof(beyond) + 4095 & ~4095)
    c.mem_map(0x2F800000, 0x1000)                # the program in ROM: only ets_set_appcpu_boot_addr
    c.mem_write(0x2F8000A8, struct.pack('<I', 0x8067))
    c.hook_add(UC_HOOK_CODE, wake, None, 0x2F8000A8, 0x2F8000A8)
    return c
def wake(uc, pc, size, user):
    at = uc.reg_read(UC_RISCV_REG_A0)
    if os.environ.get('CORES') == '1' or len(cores) > 1: return
    assert other.get(0x20587020, 4) & 7 == 3 and other.get(0x207041EC, 0) >> 16 & 255 == 255, 'the second core is not on'
    cores.append(prepare(processor(), at))
    uc.emu_stop()                                # from now on they take turns
uc = processor()
uc.mem_write(0x2F000000, b'\xA5' * 0x80000)      # the memory is not empty at the start
for k in range(count):
    kind, place, at, _, size = struct.unpack_from('<5I', data, table + 32 * k)
    assert kind == 1 and 0x2F010000 <= at and at + size <= 0x2F069000, hex(at)
    uc.mem_write(at, data[place:place + size])
out = bytearray()
keys = bytearray(sys.stdin.buffer.read().replace(b'\n', b'\r') + b'\x04') if not sys.stdin.isatty() else bytearray(b'\x04')
other = {0x20587120: 0, 0x2058711C: 1}
began = time.time()
ALLOWED = {0x20391000: 8, 0x20399000: 0x48, 0x20801000: 0x24, 0x20580000: 0x68, 0x20581000: 0x68, 0x20587000: 0x200,
           0x20589000: 4, 0x20701000: 0x58, 0x20704000: 0x21C, 0x2010F000: 0x824, 0x20109000: 0xC10, 0x20715000: 0x7C,
           0x20584000: 0x48, 0x20502000: 0x388, 0x20503000: 0xD8, 0x2C000000: 0xAC}
MEMORY = os.environ.get('PSRAM', '16')           # 0: it is not there; bad: only slow it works; ro: writing stays forbidden
other[0x2010F820] = 4
other[0x20587020] = 4
attributes = {}
analog, pages, table_of_attributes, registers = {}, {}, {}, {0: 0x0D08, 2: 0x0005, 4: 0, 8: 0x05}
table_of_attributes.update({0xBC0: 0x40000001, 0xBD0: 0x2F000000 >> 2, 0xBC1: 0x4000001D, 0xBD1: 0x2F850000 >> 2,
                            0xBC2: 0x40000001, 0xBD2: 0x40000000 >> 2, 0xBC3: 0x40000015, 0xBD3: 0x54000000 >> 2})
started = [0]

def transaction():
    '''one command for the memory outside, as rt/psram.c gives it'''
    def f(at): return other.get(0x20503000 + at, 0)
    if not (other.get(0x20704000 + 0x1E8, 0) >> 31 and other.get(0x20587068, 0) >> 5 & 3 == 1 and started[0]):
        sys.exit('the memory has no voltage or no clock')
    if f(0x34) & 3 != 1 or MEMORY == '0':
        other[0x20503058] = 0xFFFFFFFF
        return
    command, at, user = f(0x20) & 0xFFFF, f(4), f(0x18)
    dummy = (f(0x1C) & 63) + 1 if user >> 29 & 1 else 0
    if command in (0x4040, 0xC0C0):
        if command == 0x4040:
            assert dummy == 12, dummy
            other[0x20503058] = registers[at] | registers.get(at + 1, 0) << 8 | 0xABCD0000
        else: registers[at] = f(0x58) & 0xFF
        return
    n = ((f(0x24 if command else 0x28) & 0x3FF) + 1) // 8
    assert registers[0] & 0x3C == 1 << 5 | 4 << 2 and registers[4] >> 5 == 1 and registers[8] & 0x4F == 0x0B, registers
    assert dummy == (12 if command else 26) and command in (0, 0x8080)
    dqs = other.get(0x2058403C, 0)
    shift = (dqs >> 1 & 3) * 6 + (dqs >> 7 & 15) - (other.get(0x2058401C, 0) >> 4 & 15)
    fast = f(0x14) >> 16 < 7
    good = not fast or (9 <= shift <= 17 and MEMORY != 'bad')
    if command: uc.mem_write(0x50000000 + at, b''.join(struct.pack('<I', f(0x58 + k)) for k in range(0, n, 4)))
    else:
        for k in range(0, n, 4):
            other[0x20503058 + k] = struct.unpack('<I', uc.mem_read(0x50000000 + at + k, 4))[0] ^ (0 if good else 0x100)

def protection(table_of_attributes):
    '''the table of attributes: may the program write to the memory outside?'''
    last = 0
    for k in range(16):
        kind, end = table_of_attributes.get(0xBC0 + k, 0), table_of_attributes.get(0xBD0 + k, 0)
        ones = end ^ end + 1
        if kind & 1 and (kind >> 30 == 3 and end & ~ones <= 0x14000000 <= end | ones or kind >> 30 == 1 and last <= 0x14000000 < end):
            return kind
        last = end
    return 0
outside = [False]
def look(uc=None):
    '''the memory appears at 50000000h when everything is ready'''
    if outside[0] and uc and attributes[uc] is not table_of_attributes:
        if protection(attributes[uc]) & 0x18 == 0x18: uc.mem_protect(0x50000000, 0x1000000, UC_PROT_READ | UC_PROT_WRITE)
        return
    ok = (other.get(0x2050203C, 0) & 0x80000001 == 1 and len(pages) == 256 and all(pages[k] == k | 0xC00 for k in pages)
          and other.get(0x2C00009C, 0) & 1 and protection(table_of_attributes) & 0x18 == 0x18 and MEMORY not in ('0', 'ro')
          and other.get(0x20502044, 0) & 0x0CFC0000 == 0x00FC0000 & 0x00BC0000)
    if ok and not outside[0]:
        outside[0] = True
        first.mem_protect(0x50000000, 0x1000000, UC_PROT_READ | UC_PROT_WRITE)

def custom(uc, pc, size, word):
    table_of_attributes = attributes[uc]
    '''the registers BC0h to BDFh of the processor'''
    number, kind, d, s = word >> 20, word >> 12 & 7, word >> 7 & 31, word >> 15 & 31
    if number < 0xBC0:
        paper.fast(number, uc.reg_read(UC_RISCV_REG_X0 + s), kind)
        uc.reg_write(UC_RISCV_REG_PC, pc + 4)
        return
    old = table_of_attributes.get(number, 0)
    if kind == 1: table_of_attributes[number] = uc.reg_read(UC_RISCV_REG_X0 + s)
    if kind == 5: table_of_attributes[number] = s
    if d: uc.reg_write(UC_RISCV_REG_X0 + d, old)
    look(uc)
    uc.reg_write(UC_RISCV_REG_PC, pc + 4)
paper = None
if os.environ.get('PAPER'):                      # with the devices of the Metalio E-Ink4 Plus, see s31paper.py
    sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
    from s31paper import Paper
    paper = Paper(os.environ['PAPER'], int(os.environ.get('CHIP', '68'), 16), os.environ.get('BAD', ''))
    ALLOWED.update({0x20392000: 0x600, 0x20586000: 0x300, 0x20583000: 0xC00, 0x20582000: 0x100, 0x20700000: 0x278})
latch = 0
FASTER = 40                                      # so the processor seems to have less than 300 MHz, and its clock is changed

def check(at, what):
    base = at & ~0xFFF
    if (at & 0xFFF) >= ALLOWED[base]:
        sys.exit('%s at %08X' % (what, at))
    if base == 0x20399000 and other[0x20587120] & 0x13 != 0x11:
        sys.exit('the timer has no clock')

def read(uc, offset, size, base):
    at = base + offset
    check(at, 'read')
    if paper and base in (0x20582000, 0x20583000, 0x20700000, 0x20392000): return paper.read(at) & 0xFFFFFFFF
    if at == 0x20391000: return keys.pop(0) if keys else 4
    if at == 0x20391004: return 2 | (4 if keys else 0)
    if at == 0x20399004: return 1 << 29
    if at == 0x20399040: return latch >> 32
    if at == 0x20399044: return latch & 0xFFFFFFFF
    if at == 0x20587174: return other.get(at, 8) & ~260 | (0 if other.get(at, 8) & 8 else 4) | (0 if other.get(at, 8) & 512 else 256)  # done
    if at in (0x20503000, 0x20502000): return 0
    if at == 0x2C00009C: return 16
    if at == 0x20715078: return 0
    if at == 0x20587014: return 0
    return other.get(at, 0)

def write(uc, offset, size, value, base):
    global latch
    at = base + offset
    check(at, 'write')
    if paper and base in (0x20582000, 0x20583000, 0x20700000, 0x20392000): paper.write(at, value)
    elif at == 0x20391000:
        out.append(value & 255)
        if len(out) > 1 and out[-2] == 4: uc.emu_stop()
    elif at == 0x20399004: latch = int((time.time() - began) * 16e6 * FASTER)
    elif at in (0x2010F800, 0x2010F804):
        if not other.get(0x2010F018, 0) & 4 or other.get(0x2010F020, 0) >> 24 != 0x44: sys.exit('the I2C of the analog part has no clock')
        if value & 0xFF != 0x0B or at != 0x2010F804 or other.get(0x2010F81C) != 0xFFBFFF: sys.exit('wrong analog block')
        if value >> 24 & 1: analog[value >> 8 & 255] = value >> 16 & 255
        other[at] = analog.get(value >> 8 & 255, 0) << 16
    elif at == 0x20503000:
        if value & 1 << 18: transaction()
    elif at == 0x2050237C: pages[other[0x20502380]] = value
    else: other[at] = value
    if at == 0x20701054 and value & 255 == 19 << 3 | 1 and analog.get(1, 0) & 7 == 3 and analog.get(3, 0) & 0x30 == 0x30: started[0] = 1
    if at == 0x2C00009C: look()

first = uc
class Core: pass
def prepare(uc, entry):
    c = Core()
    c.uc, c.pc, c.bad = uc, entry, 0
    attributes[uc] = table_of_attributes if uc is first else dict(TABLE)
    for base in ALLOWED: uc.mmio_map(base, 0x1000, read, base, write, base)
    for k in range(0x2F010000, 0x2F069000, 4):   # Unicorn does not know these registers
        word = struct.unpack('<I', uc.mem_read(k, 4))[0]
        if word & 127 == 0x73 and (0xBC0 <= word >> 20 < 0xBE0 and word >> 12 & 7 in (1, 2, 5) or word >> 20 in (0x803, 0x805) and word >> 12 & 7 in (1, 3) and paper):
            uc.hook_add(UC_HOOK_CODE, custom, word, k, k)
    def invalid(uc, kind, at, size, value, user):
        c.bad = (kind, at & 0xFFFFFFFF)
        return False
    def error(uc, number, user):
        c.bad = number
        uc.emu_stop()
    uc.hook_add(UC_HOOK_MEM_INVALID, invalid)
    uc.hook_add(UC_HOOK_INTR, error)
    uc.reg_write(UC_RISCV_REG_SP, 0x2F07C000)
    return c
TABLE = dict(table_of_attributes)
cores = [prepare(uc, entry)]
traps = 0
turn = 0
while True:
    c = cores[turn % len(cores)]                 # they take turns
    turn += 1
    uc = c.uc
    c.bad = 0
    try:                                         # with the paper no pause: at one of the unknown registers it would be an error
        uc.emu_start(c.pc, 0xFFFFFFFE, timeout=2000000 if len(cores) == 1 and not paper else 0, count=0 if len(cores) == 1 else 20011)
    except UcError as e:
        if e.errno == UC_ERR_INSN_INVALID:       # ebreak or really a wrong one
            word = struct.unpack('<I', uc.mem_read(uc.reg_read(UC_RISCV_REG_PC), 4))[0]
            c.bad = 3 if word == 0x00100073 else 2
        elif not c.bad: sys.exit('stopped: %s at %08X' % (e, uc.reg_read(UC_RISCV_REG_PC)))
    c.pc = pc = uc.reg_read(UC_RISCV_REG_PC)
    if len(out) > 1 and out[-2] == 4: break
    if c.bad:                                    # what the processor does with an error
        traps += 1
        if traps > 100000: sys.exit(out.decode('latin-1') + '\ntoo many errors, last at %08X' % pc)
        if isinstance(c.bad, tuple):
            kind, at = c.bad
            cause = 7 if kind in (UC_MEM_WRITE_UNMAPPED, UC_MEM_WRITE_PROT) else 1 if kind in (UC_MEM_FETCH_UNMAPPED, UC_MEM_FETCH_PROT) else 5
        else:                                    # forbidden by the protection of the memory: the address is not told
            cause, at = c.bad, 0
            word = struct.unpack('<I', uc.mem_read(pc, 4))[0]
            if cause in (5, 7) and word & 3 == 3:
                low = word >> 20 if cause == 5 else (word >> 25) << 5 | word >> 7 & 31
                at = uc.reg_read(UC_RISCV_REG_X0 + (word >> 15 & 31)) + low - (low >> 11 << 12) & 0xFFFFFFFF
        uc.reg_write(UC_RISCV_REG_MSTATUS, uc.reg_read(UC_RISCV_REG_MSTATUS) | 0x1800)
        uc.reg_write(UC_RISCV_REG_MEPC, pc); uc.reg_write(UC_RISCV_REG_MCAUSE, cause); uc.reg_write(UC_RISCV_REG_MTVAL, at)
        c.pc = uc.reg_read(UC_RISCV_REG_MTVEC) & ~3
    if time.time() - began > 60: sys.exit(out.decode('latin-1') + '\ntoo slow, at %08X' % pc)
sys.stdout.buffer.write(bytes(out[:-2]).replace(b'\r', b''))
sys.stdout.flush()
if paper: paper.end()
sys.exit(out[-1])
