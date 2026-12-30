// host.js - runs programs made by enfor -wasm. The program asks for the same services as a Linux program (rt/linux.asm);
// this class answers them. Files are kept by an object with the methods of MemoryFiles below.
//
//   const p = new EnforProgram({ files, stdout: bytes => ..., stderr: bytes => ..., stdin: n => Uint8Array });
//   const code = p.run(module, ['name', 'argument', ...]);       // module: WebAssembly.Module
'use strict';

const ENOENT = -2, EBADF = -9, EISDIR = -21, ENOSYS = -38, ENOTTY = -25, ESPIPE = -29, ENOMEM = -12;

class ProgramExit extends Error {
  constructor(code) { super('exit ' + code); this.code = code; }
}

// Files in memory: a map from names to { data: Uint8Array, size }
class MemoryFiles {
  constructor() { this.map = new Map(); }
  static clean(name) { return name.replace(/\\/g, '/').replace(/^(\.\/)+/, ''); }
  put(name, bytes) { this.map.set(MemoryFiles.clean(name), { data: bytes, size: bytes.length }); }
  get(name) {
    const f = this.map.get(MemoryFiles.clean(name));
    return f ? f.data.subarray(0, f.size) : null;
  }
  names() { return [...this.map.keys()].sort(); }
  open(name, create, truncate) {               // a handle or an error number
    name = MemoryFiles.clean(name);
    let f = this.map.get(name);
    if (!f) {
      if (!create) return ENOENT;
      f = { data: new Uint8Array(4096), size: 0 };
      this.map.set(name, f);
    } else if (truncate) f.size = 0;
    return { f, at: 0 };
  }
  read(h, buf) {
    const n = Math.max(0, Math.min(buf.length, h.f.size - h.at));
    buf.set(h.f.data.subarray(h.at, h.at + n));
    h.at += n;
    return n;
  }
  write(h, buf) {
    const end = h.at + buf.length;
    if (end > h.f.data.length) {
      const d = new Uint8Array(Math.max(end, 2 * h.f.data.length));
      d.set(h.f.data.subarray(0, h.f.size));
      h.f.data = d;
    }
    if (h.at > h.f.size) h.f.data.fill(0, h.f.size, h.at);
    h.f.data.set(buf, h.at);
    h.at = end;
    h.f.size = Math.max(h.f.size, end);
    return buf.length;
  }
  size(h) { return h.f.size; }
  seek(h, at) { h.at = at; }
  tell(h) { return h.at; }
  truncate(h, n) {
    if (n > h.f.size) { const at = h.at; h.at = n; this.write(h, new Uint8Array(0)); h.at = at; }
    h.f.size = n;
  }
  close() {}
  remove(name) { return this.map.delete(MemoryFiles.clean(name)) ? 0 : ENOENT; }
  exists(name) { return this.map.has(MemoryFiles.clean(name)); }
}

class EnforProgram {
  constructor(options = {}) {
    this.files = options.files || new MemoryFiles();
    this.stdout = options.stdout || (() => {});
    this.stderr = options.stderr || this.stdout;
    this.stdin = options.stdin || (() => new Uint8Array(0));
    this.terminal = options.terminal || (() => false);     // is handle 0, 1 or 2 a terminal?
    this.env = options.env || {};
    this.gpu = options.gpu || null;
    this.maxPages = options.maxPages || 65536;
  }

  prepare(module, args, system) {
    this.handles = [null, null, null];
    this.free = [];
    this.map = Traceback.read(module);
    return this.connect(new WebAssembly.Instance(module, { env: { system } }).exports, args);
  }

  connect(x, args) {
    this.memory = x.memory;
    this.started = this.now();
    this.top = this.arguments(x.stack.value, args);
    return x;
  }

  run(module, args) {
    const x = this.prepare(module, args, (...a) => this.system(...a));
    return this.execute(x);
  }

  execute(x) {
    try {
      x.start(this.top);
      return 0;
    } catch (e) { return this.stopped(e, x); }
  }

  // the main thread of a browser does not make instances of large modules in one step
  async runLarge(module, args) {
    this.handles = [null, null, null];
    this.free = [];
    this.map = Traceback.read(module);
    const x = await WebAssembly.instantiate(module, { env: { system: (...a) => this.system(...a) } });
    return this.execute(this.connect(x.exports, args));
  }

  // the same for a program that may use the GPU (option gpu, see webgpu.js): it is suspended while the GPU works
  async runAsync(module, args) {
    if (!this.gpu) return this.run(module, args);
    const system = (n, ...a) => n < 1000 ? this.system(n, ...a) : this.askGPU(n, Number(a[0]) >>> 0, Number(a[1])).then(BigInt);
    const x = this.prepare(module, args, new WebAssembly.Suspending(system));
    this.gpu.start();
    try {
      await WebAssembly.promising(x.start)(this.top);
      return 0;
    } catch (e) { return this.stopped(e, x, f => WebAssembly.promising(f)); }
  }

  async askGPU(number, a, n) {
    if (number === 1000) return 1;
    if (number === 1001) return this.gpu.kernel(new TextDecoder().decode(new Uint8Array(this.memory.buffer, a, n).slice()).trimEnd());
    if (number === 1002) return this.gpu.run(this.memory, a);
    return ENOSYS;
  }

  stopped(e, x, wrap = f => f) {               // the exit code
    if (e instanceof ProgramExit) return e.code;
    let text = EnforProgram.message(e);
    if (!text || this.debug) throw e;
    if (this.map) {                            // before finish uses the stack
      try {
        const t = new Traceback(this, e);
        if (t.overflow !== null && /invalid memory access/.test(text))
          text = t.overflow ? 'Runtime error: stack overflow (see option -stack)' : 'Runtime error: invalid memory access';
        text += t.lines.map(l => '\n' + l).join('');
      } catch (e2) { /* only the message */ }
    }
    const end = () => { this.stderr(new TextEncoder().encode(text + '\n')); return 3; };
    try {
      const r = wrap(x.finish)(this.top);      // what could be written is written
      if (r instanceof Promise) return r.then(end, end);
    } catch (e2) { /* nothing more to do */ }
    return end();
  }

  static message(e) {                          // the same texts as in the other versions
    if (e instanceof RangeError || /call stack|too much recursion/i.test(e.message))
      return 'Runtime error: stack overflow (see option -stack)';
    if (!(e instanceof WebAssembly.RuntimeError)) return '';
    if (/divide|division|remainder|unrepresentable|integer overflow/i.test(e.message))
      return 'Runtime error: integer division by zero or overflow';
    if (/out of bounds|out-of-bounds/i.test(e.message))
      return 'Runtime error: invalid memory access or stack overflow (see option -stack)';
    return 'Runtime error: ' + e.message;
  }

  // the stack at the start of a Linux program: number of arguments, their addresses, 0, environment, 0
  arguments(top, args) {
    const bytes = new Uint8Array(this.memory.buffer), view = new DataView(this.memory.buffer);
    const encode = s => new TextEncoder().encode(s + '\0');
    const env = Object.entries(this.env).map(([k, v]) => k + '=' + v);
    let p = top + 8 * (args.length + env.length + 4);
    view.setBigUint64(top, BigInt(args.length), true);
    let q = top + 8;
    for (const list of [args, env]) {
      for (const s of list) {
        const b = encode(s);
        view.setBigUint64(q, BigInt(p), true);
        bytes.set(b, p);
        p += b.length;
        q += 8;
      }
      q += 8;
    }
    return top;
  }

  now() { return typeof performance === 'undefined' ? Date.now() : performance.now(); }

  text(at) {
    const b = new Uint8Array(this.memory.buffer);
    let e = at;
    while (b[e]) e++;
    return new TextDecoder().decode(b.slice(at, e));
  }

  handle(h) { return this.handles[h]; }

  system(number, a0, a1, a2) {
    const a = Number(a0), b = Number(a1), c = Number(a2);
    const address = x => x >>> 0;
    const r = this.answer(number, a, b, c, address);
    return typeof r === 'bigint' ? r : BigInt(r);
  }

  answer(number, a, b, c, address) {
    const part = (at, n) => new Uint8Array(this.memory.buffer, address(at), n);
    const files = this.files;
    switch (number) {
      case 0: {                                // read
        if (a === 0) {
          const d = this.stdin(c);
          part(b, d.length).set(d);
          return d.length;
        }
        const h = this.handle(a);
        return h ? files.read(h, part(b, c)) : EBADF;
      }
      case 1: {                                // write
        if (a === 1 || a === 2) {
          (a === 1 ? this.stdout : this.stderr)(part(b, c).slice());
          return c;
        }
        const h = this.handle(a);
        return h ? files.write(h, part(b, c)) : EBADF;
      }
      case 2: {                                // open: name, flags
        const h = files.open(this.text(address(a)), (b & 0x40) !== 0, (b & 0x200) !== 0, b & 3);
        if (typeof h === 'number') return h;
        let k = this.handles.indexOf(null, 3);
        if (k < 0) k = this.handles.push(null) - 1;
        this.handles[k] = h;
        return k;
      }
      case 3: {                                // close
        const h = this.handle(a);
        if (!h) return EBADF;
        files.close(h);
        this.handles[a] = null;
        return 0;
      }
      case 4:                                  // stat: only the kind of the file is looked at
      case 5: {
        if (number === 4 && !files.exists(this.text(address(a)))) return ENOENT;
        new DataView(this.memory.buffer).setUint32(address(b) + 24, 0x8000 | 0o644, true);
        return 0;
      }
      case 8: {                                // lseek
        const h = this.handle(a);
        if (!h) return a <= 2 ? ESPIPE : EBADF;
        const at = b + (c === 0 ? 0 : c === 1 ? files.tell(h) : files.size(h));
        files.seek(h, at);
        return at;
      }
      case 9: return this.allocate(b);         // mmap
      case 11: this.free.push([address(a), b]); return 0;
      case 16: return this.terminal(a) ? 0 : ENOTTY;
      case 24: return 0;
      case 77: {
        const h = this.handle(a);
        if (!h) return EBADF;
        files.truncate(h, b);
        return 0;
      }
      case 87: return files.remove(this.text(address(a)));
      case 91: case 95: return 0;
      case 228: {                              // clock_gettime: 0 date, 1 any start, 2 time of the program
        const ms = a === 0 ? Date.now() : a === 2 ? this.now() - this.started : this.now();
        const v = new DataView(this.memory.buffer), s = Math.floor(ms / 1000);
        v.setBigInt64(address(b), BigInt(s), true);
        v.setBigInt64(address(b) + 8, BigInt(Math.floor((ms - 1000 * s) * 1e6)), true);
        return 0;
      }
      case 60: case 231: throw new ProgramExit(a & 255);
      default: return ENOSYS;
    }
  }

  allocate(n) {                                // the first gap that is large enough, or new memory
    n = Math.ceil(n / 65536) * 65536;
    this.free.sort((p, q) => p[0] - q[0]);
    for (let k = 1; k < this.free.length; k++) {           // neighbours belong together
      const p = this.free[k - 1], q = this.free[k];
      if (p[0] + p[1] === q[0]) { p[1] += q[1]; this.free.splice(k--, 1); }
    }
    for (const f of this.free) f[1] = Math.floor(f[1] / 65536) * 65536;
    for (let k = 0; k < this.free.length; k++) {
      const f = this.free[k];
      if (f[1] < n) continue;
      const at = f[0];
      f[0] += n;
      f[1] -= n;
      if (f[1] === 0) this.free.splice(k, 1);
      return at;
    }
    const pages = n / 65536;
    if (this.memory.buffer.byteLength / 65536 + pages > this.maxPages) return ENOMEM;
    try { return this.memory.grow(pages) * 65536; } catch (e) { return ENOMEM; }
  }
}

// After a trap: the procedures that were active, as lib/r_io.f90 (tb_walk) shows them after other errors. A program made
// with the table (not -notraceback) has the custom section enfor.traceback (src/m_emit.f90, wasm_map), and the memory
// has the frame of the innermost procedure in Fortran (tbframe in rt/rtx64.asm), where its caller has written its own
// frame and the return address, as on x86-64. The chain of frames gives the callers with their lines in every browser; Error.stack gives
// the innermost procedure (with the place in the module where the browser tells it) and confirms the chain.
class Traceback {
  static read(module) {                       // the custom section, or null
    let s;
    try { s = WebAssembly.Module.customSections(module, 'enfor.traceback'); } catch (e) { return null; }
    if (!s || !s.length) return null;
    const b = new Uint8Array(s[0]);
    let p = 0;
    const next = () => { let v = 0, f = 1, x; do { x = b[p++]; v += (x & 127) * f; f *= 128; } while (x & 128); return v; };
    const m = { table: next(), frame: next(), from: next(), to: next(), funcs: [], places: [], values: [] };
    const n = next();
    for (let k = 1; k <= n; k++) m.funcs[k] = { at: next(), frame: next() - 1, fortran: next() === 1 };
    m.order = m.funcs.filter(f => f && f.fortran).sort((f, g) => f.at - g.at);
    let w = 0, v = 0;
    while (p < b.length) {
      w += next();
      const z = next();
      v += z % 2 === 0 ? z / 2 : -(z + 1) / 2;
      m.places.push(w);
      m.values.push(v);
    }
    return m;
  }

  static frames(e) {                           // the functions of the module in Error.stack, the innermost first
    const list = [];
    for (const line of String((e && e.stack) || '').split('\n')) {
      const r = /wasm-function\[(\d+)\](?::0x([0-9a-f]+))?/i.exec(line);
      if (r) list.push({ f: +r[1], off: r[2] === undefined ? null : parseInt(r[2], 16) });
    }
    return list;
  }

  constructor(program, e) {
    const m = program.map, view = new DataView(program.memory.buffer), bytes = new Uint8Array(program.memory.buffer);
    this.m = m;
    this.lines = [];
    this.overflow = null;                      // after an access outside the memory: did the stack overflow?
    const t = m.table, word4 = k => view.getInt32(t + k - 1, true), byte = k => bytes[t + k - 1];
    this.word4 = word4;
    this.byte = byte;
    const base = word4(1), size = word4(5), high = program.top, inner = [];
    for (const s of Traceback.frames(e)) {
      const f = m.funcs[s.f];
      if (f && f.fortran) inner.push({ f, off: s.off });
    }
    if (!inner.length) return;
    const last = view.getUint32(m.frame, true);
    this.overflow = last < Math.max(inner[0].f.frame, 0) + 4096;
    const on = a => a >= 16 && a <= high - 16 && a % 8 === 0;
    const word8 = a => Number(view.getBigUint64(a, true));
    const chain = [];                          // return addresses
    let bp = last;
    while (on(bp) && chain.length < 100000000) {
      const next = word8(bp), ret = word8(bp + 8);
      if (ret <= base || ret > base + size) break;
      chain.push(ret);
      if (next <= bp) break;
      bp = next;
    }
    this.base = base;
    const same = (a, b) => JSON.stringify(this.decode(a - base)) === JSON.stringify(this.decode(b - base));
    let good = chain.length >= inner.length - 1;
    for (let k = 1; k < inner.length && good; k++) {        // the browser and the chain name the same procedures
      const r = chain[k - 1];
      if (this.owner(r - 1) !== inner[k].f) good = false;
      if (inner[k].off !== null) {                          // and the same lines, where the browser tells the place
        const a = this.place(inner[k].off);
        if (a === null || !same(a, r - 1)) good = false;
      }
    }
    const at = [];                             // places in the code, or functions without a place
    const first = inner[0].off === null ? null : this.place(inner[0].off);
    at.push(first === null ? { f: inner[0].f } : { at: first - base });
    if (good) {
      for (const r of chain) at.push({ at: r - 1 - base });
    } else {
      for (const s of inner.slice(1)) {
        const a = s.off === null ? null : this.place(s.off);
        at.push(a === null ? { f: s.f } : { at: a - base });
      }
    }
    this.walk(at, false);
    this.walk(at, true);
  }

  owner(a) {                                   // the function in Fortran with the x64 address a
    const o = this.m.order;
    let lo = 0, hi = o.length - 1;
    if (hi < 0 || a < o[0].at) return null;
    while (lo < hi) {
      const mid = (lo + hi + 1) >> 1;
      if (o[mid].at <= a) lo = mid; else hi = mid - 1;
    }
    return o[lo];
  }

  place(off) {                                 // the x64 address of a place in the module, or null
    const p = this.m.places;
    let lo = 0, hi = p.length - 1;
    if (hi < 0 || off < p[0]) return null;
    while (lo < hi) {
      const mid = (lo + hi + 1) >> 1;
      if (p[mid] <= off) lo = mid; else hi = mid - 1;
    }
    const v = this.m.values[lo];
    return v === 0 ? null : this.m.from + v - 1;
  }

  // the same as tb_walk: once to count the lines and to find the width of the names, once to show them
  walk(list, show) {
    const FIRST = 20, LAST = 10;
    if (!show) this.width = 8;
    let shown = 0, lastName = -1, lastLine = 0, count = 0;
    const done = () => {
      if (count === 0) return;
      shown++;
      let p = this.word4(21) + 1;
      for (let k = 0; k < lastName; k++) p += this.byte(p) + 2;
      const n = this.byte(p), f = this.byte(p + n + 1);
      if (!show) {
        this.width = Math.max(this.width, Math.min(n, 40));
        count = 0;
        return;
      }
      if (shown > FIRST && shown <= this.total - LAST) {
        if (shown === FIRST + 1) this.lines.push('  ... ' + (this.total - FIRST - LAST) + ' more');
        count = 0;
        return;
      }
      let s = '  ' + this.text(p + 1, n);
      if (lastLine !== null) {
        let q = 49;
        for (let k = 0; k < f; k++) q += this.byte(q) + 1;
        s = s.padEnd(2 + Math.max(n, this.width) + 2) + this.text(q + 1, this.byte(q)) + ':' + lastLine;
      }
      if (count > 1) s += '  (' + count + ' times)';
      this.lines.push(s);
      count = 0;
    };
    const one = (name, line) => {
      if (name === lastName && line === lastLine && count > 0) { count++; return; }
      done();
      lastName = name;
      lastLine = line;
      count = 1;
    };
    for (const a of list) {
      if (a.f) {                               // only the name: the line is not known
        const d = this.decode(a.f.at - this.base);
        if (d.length) one(d[d.length - 1][0], null);
      } else {
        for (const [name, line] of this.decode(a.at)) one(name, line);
      }
    }
    done();
    if (!show) this.total = shown;
  }

  text(k, n) {
    let s = '';
    for (let j = 0; j < n; j++) s += String.fromCharCode(this.byte(k + j));
    return s;
  }

  decode(at) {                                 // the procedures and lines at a place, the innermost first
    const DEPTH = 16, stack = [];
    let rp = this.word4(25) + 1, pos = 0, name = -1, line = 0, top = 0;
    const end = this.word4(29);
    const varint = () => { let v = 0, f = 1, x; do { x = this.byte(rp++); v += (x & 127) * f; f *= 128; } while (x & 128); return v; };
    const zigzag = l => l % 2 === 0 ? l / 2 : -(l + 1) / 2;
    if (at < 0) return [];
    while (rp <= end) {
      const b = this.byte(rp++);
      if (b < 240) {
        if (pos + b > at) break;
        pos += b;
        line += this.byte(rp++) - 128;
        continue;
      }
      const d = varint();
      if (pos + d > at) break;
      pos += d;
      if (b === 240) line += zigzag(varint());
      else if (b === 241) { name = varint(); line = varint(); top = 0; }
      else if (b === 242) {
        const k = varint(), l = varint();
        top++;
        if (top <= DEPTH) stack[top] = [name, line];
        name = k;
        line = l;
      } else if (b === 243) {
        if (top > 0) {
          if (top <= DEPTH) [name, line] = stack[top];
          top--;
        }
      } else { name = -1; line = 0; top = 0; }
    }
    if (name < 0) return [];
    const r = [[name, line]];
    for (let k = Math.min(top, DEPTH); k >= 1; k--) r.push(stack[k]);
    return r;
  }
}

if (typeof Error.stackTraceLimit === 'number' && Error.stackTraceLimit < 200) Error.stackTraceLimit = 200;

if (typeof module !== 'undefined') module.exports = { EnforProgram, MemoryFiles, ProgramExit, Traceback };
