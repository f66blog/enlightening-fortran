// webgpu.js - the GPU for programs made with -wasm -gpu, see lib/f_webgpu.f90 and src/m_wgsl.f90.
//
//   const gpu = await EnforGPU.create(text => ...);      // null: no WebGPU, or the browser cannot suspend programs
//   const p = new EnforProgram({ gpu, ... }); const code = await p.runAsync(module, args);
//
// A program in WebAssembly cannot wait for the GPU, which only answers through promises. So the browser suspends it
// (JavaScript Promise Integration: WebAssembly.Suspending and WebAssembly.promising).
'use strict';

class EnforGPU {
  static async create(note = () => {}) {
    if (typeof WebAssembly.Suspending !== 'function') { note('このブラウザはWebAssemblyの一時停止（JSPI）に対応していません'); return null; }
    const adapter = typeof navigator !== 'undefined' && navigator.gpu && await navigator.gpu.requestAdapter({ powerPreference: 'high-performance' });
    if (!adapter) { note('WebGPUの使えるGPUがありません'); return null; }
    const L = adapter.limits;
    const device = await adapter.requestDevice({
      requiredLimits: { maxStorageBufferBindingSize: L.maxStorageBufferBindingSize, maxBufferSize: L.maxBufferSize }
    });
    return new EnforGPU(device, note);
  }

  constructor(device, note) {
    this.device = device;
    this.note = note;
    this.lost = false;
    device.lost.then(i => { this.lost = true; if (i.reason !== 'destroyed') note('GPUが止まりました: ' + i.message); });
    this.most = Math.min(device.limits.maxStorageBufferBindingSize, device.limits.maxBufferSize);
    const U = GPUBufferUsage;
    this.par = device.createBuffer({ size: 1600, usage: U.STORAGE | U.COPY_DST });
    this.uni = device.createBuffer({ size: 16, usage: U.UNIFORM | U.COPY_DST });
    const types = ['read-only-storage', 'storage', 'uniform', 'storage'];
    this.layouts = [3, 4].map(n => {           // without and with results of reduce
      const set = device.createBindGroupLayout({
        entries: types.slice(0, n).map((type, binding) => ({ binding, visibility: GPUShaderStage.COMPUTE, buffer: { type } }))
      });
      return { set, pipeline: device.createPipelineLayout({ bindGroupLayouts: [set] }) };
    });
    this.start();
  }

  start() {                                    // of a program
    this.kernels = [null];
    if (!this.known) this.known = new Map();   // programs from earlier: a browser needs time to translate them
    this.runs = 0;
    this.time = 0;
  }

  // buffers are used again if they are large enough
  buffer(name, size, usage) {
    size = Math.max(65536, size);
    const b = this[name];
    if (b && b.size >= size) return b;
    if (b) b.destroy();
    this[name] = this.device.createBuffer({ size: Math.min(this.most, Math.ceil(size * 1.25 / 256) * 256), usage });
    return this[name];
  }

  async kernel(text) {                         // its number, or -1
    const d = this.device;
    if (this.lost) return -1;
    if (this.known.has(text)) return this.kernels.push(this.known.get(text)) - 1;
    d.pushErrorScope('validation');
    const module = d.createShaderModule({ code: text });
    const info = await module.getCompilationInfo();
    const wrong = info.messages.filter(m => m.type === 'error');
    await d.popErrorScope();
    if (wrong.length) {
      const m = wrong[0];
      this.note(`WGSLの誤り: ${m.message}（${text.split('\n')[m.lineNum - 1] || ''}）`);
      return -1;
    }
    const k = { module, id: /^@id\(1\)/m.test(text), reduces: text.includes('@binding(3)'), pipelines: [], rate: 0 };
    this.known.set(text, k);
    return this.kernels.push(k) - 1;
  }

  async pipeline(k, close) {
    if (!k.pipelines[close]) {
      try {
        k.pipelines[close] = await this.device.createComputePipelineAsync({
          layout: this.layouts[+k.reduces].pipeline, compute: { module: k.module, entryPoint: 'main', constants: k.id ? { 1: close } : {} }
        });
      } catch (e) {
        this.note('GPUのプログラムを作れませんでした: ' + e.message);
        return null;
      }
    }
    return k.pipelines[close];
  }

  // request: see subroutine go in lib/f_webgpu.f90. 1: done, 0: the CPU must do it (nothing has been changed)
  async run(memory, at) {
    const d = this.device, U = GPUBufferUsage, begin = performance.now();
    if (this.lost) return 0;
    const r = Array.from(new BigInt64Array(memory.buffer.slice(at, at + 72 * 8)), Number);
    const [number, parAt, npar, regions, total, close, rank, red, howAt, valuesAt, work, care] = r;
    const k = this.kernels[number];
    if (!k || total > this.most) return 0;
    const pipeline = await this.pipeline(k, close);
    if (!pipeline) return 0;
    const parts = [];
    for (let i = 0; i < regions; i++) {
      const [address, place, bytes, changed] = r.slice(12 + 4 * i, 16 + 4 * i);
      parts.push({ address, place, bytes, changed });
    }
    const p = new Int32Array(memory.buffer.slice(parAt, parAt + 1600));
    // --- how many iterations at once?
    const extent = p[rank - 1], group = [64, 8, 4][rank - 1];
    if ((rank >= 2 && p[0] > 65535 * group) || (rank === 3 && p[1] > 65535 * group)) return 0;
    let wide = group, last = group, across = 1, limit;
    if (red > 0) {                             // every group gives a result, everybody calculates p(4) iterations
      const all = p.slice(0, rank).reduce((a, b) => a * b, 1);
      p[3] = Math.max(1, Math.min(64, Math.floor(all / 65536), Math.ceil(p[0] / group)));
      wide = group * p[3];
      if (rank > 1) across = Math.ceil(p[0] / wide);
      if (rank > 2) across *= Math.ceil(p[1] / group);
      if (rank === 1) last = wide;
      limit = Math.min(65535, Math.floor((1 << 24) / (4 * red * across))) * last;
      if (limit < last) return 0;
    } else limit = 65535 * group;
    const resultBytes = n => 4 * red * across * Math.ceil(n / last);
    // --- to the GPU
    d.pushErrorScope('out-of-memory');
    d.pushErrorScope('validation');
    const mem = this.buffer('mem', total, U.STORAGE | U.COPY_DST | U.COPY_SRC);
    for (const a of parts) d.queue.writeBuffer(mem, a.place, memory.buffer, a.address, a.bytes);
    d.queue.writeBuffer(this.par, 0, p);
    const res = red > 0 ? this.buffer('res', resultBytes(Math.min(limit, extent)), U.STORAGE | U.COPY_SRC) : null;
    const entries = [{ binding: 0, resource: { buffer: this.par } }, { binding: 1, resource: { buffer: mem } }, { binding: 2, resource: { buffer: this.uni } }];
    if (res) entries.push({ binding: 3, resource: { buffer: res } });
    const set = d.createBindGroup({ layout: this.layouts[+k.reduces].set, entries });
    const values = red > 0 ? this.values(memory, howAt, valuesAt, red) : null;
    // --- parts of about 0.1 s, because systems stop programs that occupy the GPU for seconds
    const per = work / extent;
    let allowed = k.rate || (care === 2 ? per * last : 1.5e8), shift = 0;
    if (!k.rate && care === 1) allowed = Math.min(allowed, work / 16);
    while (shift < extent) {
      let n = Math.min(limit, extent - shift, Math.max(last, Math.floor(allowed / per / last) * last));
      d.queue.writeBuffer(this.uni, 0, new Uint32Array([shift, 0, 0, 0]));
      const e = d.createCommandEncoder(), pass = e.beginComputePass();
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, set);
      const g = Math.ceil(n / last);
      if (rank === 1) pass.dispatchWorkgroups(g);
      if (rank === 2) pass.dispatchWorkgroups(Math.ceil(p[0] / wide), g);
      if (rank === 3) pass.dispatchWorkgroups(Math.ceil(p[0] / wide), Math.ceil(p[1] / group), g);
      pass.end();
      const t = performance.now();
      if (res) {
        const bytes = resultBytes(n), back = this.buffer('back', bytes, U.MAP_READ | U.COPY_DST);
        e.copyBufferToBuffer(res, 0, back, 0, bytes);
        d.queue.submit([e.finish()]);
        try { await back.mapAsync(GPUMapMode.READ, 0, bytes); } catch (x) { break; }
        this.collect(values, new Int32Array(back.getMappedRange(0, bytes)), red);
        back.unmap();
      } else {
        d.queue.submit([e.finish()]);
        if (n < extent || shift > 0) await d.queue.onSubmittedWorkDone();
      }
      const ms = performance.now() - t;
      shift += n;
      if (n < extent) allowed = ms < 25 ? Math.max(allowed, 4 * per * n) : Math.max(per * last, per * n * Math.min(4, 100 / ms));
      if (this.lost) break;
    }
    k.rate = allowed;
    // --- back
    const changed = parts.filter(a => a.changed), bytes = changed.reduce((s, a) => s + a.bytes, 0);
    let copy = null;
    if (bytes > 0 && !this.lost) {
      const back = this.buffer('back', bytes, U.MAP_READ | U.COPY_DST), e = d.createCommandEncoder();
      let q = 0;
      for (const a of changed) { e.copyBufferToBuffer(mem, a.place, back, q, a.bytes); q += a.bytes; }
      d.queue.submit([e.finish()]);
      try {
        await back.mapAsync(GPUMapMode.READ, 0, bytes);
        copy = back;
      } catch (x) { /* lost */ }
    }
    const wrong = await d.popErrorScope(), full = await d.popErrorScope();
    if (wrong || full || this.lost || (bytes > 0 && !copy)) {
      if (copy) copy.unmap();
      this.note('GPUの代わりにCPUで計算します' + (wrong || full ? ': ' + (wrong || full).message : ''));
      this.kernels[number] = null;
      return 0;
    }
    if (copy) {
      const from = new Uint8Array(copy.getMappedRange(0, bytes)), to = new Uint8Array(memory.buffer);
      let q = 0;
      for (const a of changed) { to.set(from.subarray(q, q + a.bytes), a.address); q += a.bytes; }
      copy.unmap();
    }
    if (values) values.store();
    this.runs++;
    this.time += performance.now() - begin;
    return 1;
  }

  // ---- reduce: the results of the groups are put together here
  values(memory, howAt, valuesAt, red) {
    const how = new Int32Array(memory.buffer.slice(howAt, howAt + 8 * red)), x = [];
    const v = new DataView(memory.buffer);
    for (let i = 0; i < red; i++) x.push(how[2 * i + 1] === 2 ? v.getFloat32(valuesAt + 8 * i, true) : v.getInt32(valuesAt + 8 * i, true));
    return { how, x, store: () => {
      const v = new DataView(memory.buffer);
      for (let i = 0; i < red; i++) {
        if (how[2 * i + 1] === 2) { v.setBigInt64(valuesAt + 8 * i, 0n, true); v.setFloat32(valuesAt + 8 * i, x[i], true); }
        else v.setBigInt64(valuesAt + 8 * i, BigInt(x[i]), true);
      }
    } };
  }

  collect(values, r, red) {
    const { how, x } = values, f = new Float32Array(r.buffer, r.byteOffset, r.length);
    for (let i = 0; i < red; i++) {
      let a = x[i];
      const op = how[2 * i], real = how[2 * i + 1] === 2;
      for (let j = i; j < r.length; j += red) {
        const b = real ? f[j] : r[j];
        switch (op) {
          case 1: a = real ? a + b : (a + b) | 0; break;
          case 2: a = real ? a * b : Math.imul(a, b); break;
          case 3: a = Math.max(a, b); break;
          case 4: a = Math.min(a, b); break;
          case 5: case 8: a &= b; break;
          case 6: case 9: a |= b; break;
          case 10: a = a ^ b ^ 1; break;
          default: a ^= b;
        }
      }
      x[i] = a;
    }
  }
}

if (typeof module !== 'undefined') module.exports = { EnforGPU };
