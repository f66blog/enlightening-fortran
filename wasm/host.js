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
    const text = EnforProgram.message(e);
    if (!text || this.debug) throw e;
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

if (typeof module !== 'undefined') module.exports = { EnforProgram, MemoryFiles, ProgramExit };
