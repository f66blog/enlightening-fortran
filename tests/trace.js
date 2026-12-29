// trace.js - reports the stores and system calls of a module made with -trace, for trace.py
const { EnforProgram } = require('../wasm/host.js'), fs = require('fs');
const out = [], limit = +(process.argv[3] || 3e6);
const flush = () => { fs.writeSync(1, out.join('\n') + '\n'); out.length = 0; };
let n = 0;
const p = new EnforProgram({ stdout: b => process.stderr.write(b) });
p.debug = true;
const start = p.arguments.bind(p), system = p.system.bind(p);
p.arguments = (top, args) => {
  const r = start(top, args);
  out.push('A ' + Buffer.from(p.memory.buffer, top, 256).toString('hex'));
  return r;
};
p.system = (k, a, b, c, ...rest) => {
  if (k === 9999) {
    out.push(`S ${a} ${b} ${BigInt.asUintN(64, c)}`);
    if (++n > limit) { flush(); process.exit(1); }
    if (out.length > 10000) flush();
    return 0n;
  }
  if (k === 231) out.push('C 231');
  const r = system(k, a, b, c, ...rest);
  const m = k === 0 && r > 0n ? Number(r) : k === 4 || k === 5 ? 144 : k === 228 ? 16 : 0;       // memory that it wrote
  const more = m ? `${b} 0x01${Buffer.from(p.memory.buffer, Number(b), m).toString('hex')} ` : '';
  out.push(`C ${k} ${a} ${b} ${more}${r}`);
  return r;
};
try { p.run(new WebAssembly.Module(fs.readFileSync(process.argv[2])), ['x']); } catch (e) { process.stderr.write(e.stack.split('\n').slice(0, 4).join('\n') + '\n'); }
flush();
