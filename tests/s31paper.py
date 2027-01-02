# The devices of the Metalio E-Ink4 Plus that samples/eink4.f90 uses, for s31sim.py (PAPER=picture.pgm): the pins, the chips
# at the I2C, and the e-paper itself: shift registers and gates; every pixel counts the frames to black and to white.
import os, sys
import numpy as np
ROWS, COLUMNS = 684, 1216
LIGHT = np.array([.05, .21, .50, .70, .78, .84, .88, .94, .95, .96, .97, .98, .99, 1, 1, 1])    # as in samples/eink4.f90
TONES = np.round(255 * LIGHT ** (1 / 2.2))

class Paper:
    def __init__(self, picture, chip=0x68, bad=''):
        self.picture, self.chip, self.bad = picture, chip, bad
        self.out = [0, 0]; self.enable = [0, 0]; self.sel = {}; self.mux = {}
        self.regs = {0x20: {2: 0xFF, 3: 0xFF, 6: 0xFF, 7: 0xFF}, chip: {}, 0x38: {}}
        self.level = np.zeros((ROWS, COLUMNS), np.int32)       # 0 black ... 15 white; at the start anything
        self.level[::2] = 9
        self.net = np.zeros((ROWS, COLUMNS), np.int32)
        self.shift = []; self.latched = None; self.row = None; self.frames = 0; self.token = False
        self.sda = self.scl = 1; self.state = 0; self.bits = []; self.pull = 0; self.who = None; self.register = None; self.send = None
        self.reads = 0; self.open = 0; self.clocks = 0
        # TOUCH=1: a finger draws a line, touches the first mark, draws a circle, touches the third mark; None: no finger
        self.finger = [None] * 3 + [(100 + 45 * k, 200 + 75 * k) for k in range(5)] + [None] * 4 + [(100, 1600)] + [None] * 4 + [
            (int(340 + 200 * np.cos(k / 2)), int(600 + 200 * np.sin(k / 2))) for k in range(5)] + [None, (300, 1600), None] if os.environ.get('TOUCH') else []
        self.push = int(os.environ.get('PUSH', '1'))           # 3: a few frames are enough, as in reality
    def powered(self):
        r = self.regs[0x20]
        return r[2] & 3 == 3 and r[6] & 7 == 0 and self.regs[self.chip].get({0x68: 1, 0x62: 0}[self.chip]) == {0x68: 0x3F, 0x62: 0xC0}[self.chip]
    def value(self, who, register):
        r = self.regs[who]
        if who == 0x38:
            if register == 2 and len(self.finger) > 1: self.finger.pop(0); os.environ.get('TRACE') and print(len(self.finger), self.finger[0], self.frames, file=sys.stderr, flush=True)
            p = self.finger[0]
            return 0 if p is None or not 2 <= register < 7 else [1, 0x80 | p[0] >> 8, p[0] & 255, p[1] >> 8, p[1] & 255][register - 2]
        if who == 0x20 and register == 0: return (r[2] & 0x7F) | (0x80 if r[2] & 2 and self.bad != 'power' else 0)
        if who == 0x68 and register == 15: return 0xFA if self.powered() else 0
        if who == 0x62 and register == 7: return 1
        return r.get(register, 0)
    def alive(self, who):
        if who == 0x20: return True
        if who == 0x38: return bool(self.finger) and self.regs[0x20][3] >> 2 & 1 == 1
        r = self.regs[0x20][2]
        return who == self.chip and (r & 4 if who == 0x68 else r & 2) != 0
    def i2c(self):
        '''the lines after a change: 0 if somebody drives them'''
        scl = 0 if self.enable[0] & 2 else 1
        sda = 0 if self.enable[0] & 1 or self.pull else 1
        old_sda, old_scl, self.sda, self.scl = self.sda, self.scl, sda, scl
        if scl and old_scl and old_sda != sda:
            if not sda: self.state, self.bits, self.who, self.send, self.register = 1, [], None, None, getattr(self, 'register', None)
            else: self.state, self.pull = 0, 0
            return
        if not self.state: return
        if scl and not old_scl: self.bits.append(sda)
        if not scl and old_scl:
            n = len(self.bits)
            if n == 8:
                if self.send is None: self.take(sum(b << 7 - k for k, b in enumerate(self.bits)))
                else: self.pull = 0
            elif n == 9:
                last = self.bits[8]
                self.bits = []; self.pull = 0
                if last: self.state = 0; self.send = None     # no answer: that was all
                elif self.send is not None and self.after: self.after = False; self.pull = 0 if self.send >> 7 & 1 else 1
                elif self.send is not None:                   # the next register
                    self.register += 1
                    self.send = self.value(self.who, self.register)
                    self.pull = 0 if self.send >> 7 & 1 else 1
            elif self.send is not None and n: self.pull = 0 if self.send >> 7 - n & 1 else 1
            self.sda = 0 if self.enable[0] & 1 or self.pull else 1
    def take(self, byte):
        if self.who is None:
            self.who = byte >> 1
            if not self.alive(self.who): self.state = 0; return
            self.reading = byte & 1
            if self.reading: self.next = self.value(self.who, self.register); self.pull = 1; self.after = True; self.later = self.next
            else: self.register = None
        elif self.register is None: self.register = byte
        else:
            self.regs[self.who][self.register] = byte
            if self.who == 0x20 and self.register == 3 and byte & 8: sys.exit('the board would switch itself off')
            self.register += 1
        self.pull = 1
        if self.reading: self.send = self.next
    def pins(self, bank, new):
        old, self.out[bank] = self.out[bank], new
        up, down = new & ~old, old & ~new
        if bank == 0:
            if up >> 16 & 1:                                   # XCL
                self.clocks += 1
                if not new >> 4 & 1: self.shift.append(new >> 8 & 255)
            if down >> 17 & 1:                                 # XLE
                n = len(self.shift)
                if n == 0: return                              # the test of the pins
                assert n == COLUMNS // 4, 'bytes in a row: %d' % n
                b = np.array(self.shift, np.uint8)
                self.latched = np.stack([b >> 6 & 3, b >> 4 & 3, b >> 2 & 3, b & 3], 1).reshape(-1)
                self.shift = []
        elif up >> 8 & 1:                                      # CKV: the gates take SPV here, and only with MODE
            if not new >> 3 & 1:
                self.row = -4 if self.out[0] >> 19 & 1 else None
                self.frames += 1
            elif self.row is not None: self.row += 1
            if self.row is not None and 0 <= self.row < ROWS and self.latched is not None:
                assert self.out[0] >> 19 & 1 and self.out[0] >> 18 & 1 and self.powered(), 'no voltage'
                step = np.where(self.latched == 1, -1, np.where(self.latched == 2, 1, 0))
                self.net[self.row] += step
                self.level[self.row] = np.clip(self.level[self.row] + step * self.push, 0, 15)
    def fast(self, number, value, kind):
        '''the fast lines of the first core: signals 214 to 221'''
        if number == 0x803:
            assert kind == 3
            self.enabled = getattr(self, 'enabled', 0) | value
            return
        assert value & ~self.enabled == 0, 'the fast line is no output'
        new = self.out[0]
        for pin in range(8, 17):
            signal = self.mux.get(0x20583AF4 + 4 * pin, 256) & 511
            if 214 <= signal < 222: new = new & ~(1 << pin) | (value >> signal - 214 & 1) << pin
        if new != self.out[0]: self.pins(0, new)
    def read(self, at):
        if at == 0x20583064:
            self.reads += 1
            self.outputs = self.out[0] & self.enable[0]
            return (self.out[0] & self.enable[0] & ~3) | (self.sda | self.scl << 1)
        if at == 0x20583068: return self.out[1] & self.enable[1]
        if at == 0x20583004: return self.out[0]
        if at == 0x20583010: return self.out[1]
        if at == 0x20583034: return self.enable[0]
        if at == 0x20583040: return self.enable[1]
        return self.mux.get(at, 0x1000 if at >> 12 == 0x20582 else 0xFFFFFFFF if at >> 12 == 0x20700 else 0 if at >> 12 == 0x20392 else 256)
    def light(self):
        '''the two outputs of the PWM device, of 1024'''
        return tuple(self.mux.get(0x20392010 + 20 * k, 0) >> 4 if self.mux.get(0x20583AF4 + 4 * (6 + k), 256) & 511 == 126 + k else 0
                     for k in range(2))
    def write(self, at, v):
        if at >> 12 == 0x20392:
            self.mux[at] = v
            if at & 0xFFF in (0x0C, 0x20) and v >> 31:
                self.mux[at + 4] = self.mux[at - 4]
                assert self.mux[at + 4] >> 4 <= 102, 'too bright'
            self.seen = getattr(self, 'seen', set()) | {self.light()}
            return
        a = at - 0x20583000
        if a == 4: self.pins(0, v)
        elif a == 8: self.pins(0, self.out[0] | v)
        elif a == 12: self.pins(0, self.out[0] & ~v)
        elif a == 0x14: self.pins(1, self.out[1] | v)
        elif a == 0x18: self.pins(1, self.out[1] & ~v)
        elif a == 0x34: self.enable[0] = v; self.i2c()
        elif a == 0x40: self.enable[1] = v
        else: self.mux[at] = v
    def end(self):
        if hasattr(self, 'seen'): print('light: at the end', self.light(), 'at most', tuple(max(x[k] for x in self.seen) for k in (0, 1)))
        want0, want1 = 0xFFF10, 1 << 3 | 1 << 5 | 1 << 8
        print('paper: frames %d, pins %s, net current: %d to %d, voltages now %s' % (self.frames,
              'ok' if self.enable[0] & want0 == want0 and self.enable[1] == want1 else 'WRONG', self.net.min(), self.net.max(),
              'ON' if self.powered() or self.regs[0x20][2] & 7 else 'off'))
        upright = self.level[::-1].T                           # (y, x): row r is x = 683 - r
        with open(self.picture, 'wb') as f:
            f.write(b'P5 %d %d 255\n' % (ROWS, COLUMNS) + (TONES[upright]).astype(np.uint8).tobytes())
