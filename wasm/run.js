#!/usr/bin/env node
// run.js - runs a program made by enfor -wasm with Node.js:  node run.js program.wasm [arguments]
'use strict';
const fs = require('fs');
const { EnforProgram } = require('./host.js');

class DiskFiles {                              // the files of the computer
  static error(e) { return -(e.errno ? Math.abs(e.errno) : 5); }
  open(name, create, truncate, mode) {
    const C = fs.constants;
    let flags = [C.O_RDONLY, C.O_WRONLY, C.O_RDWR][mode];
    if (create) flags |= C.O_CREAT;
    if (truncate) flags |= C.O_TRUNC;
    try {
      const fd = fs.openSync(name, flags);
      if (fs.fstatSync(fd).isDirectory()) { fs.closeSync(fd); return -21; }
      return { fd, at: 0 };
    } catch (e) { return DiskFiles.error(e); }
  }
  read(h, buf) { const n = fs.readSync(h.fd, buf, 0, buf.length, h.at); h.at += n; return n; }
  write(h, buf) {
    let n = 0;
    while (n < buf.length) n += fs.writeSync(h.fd, buf, n, buf.length - n, h.at + n);
    h.at += n;
    return n;
  }
  size(h) { return fs.fstatSync(h.fd).size; }
  seek(h, at) { h.at = at; }
  tell(h) { return h.at; }
  truncate(h, n) { fs.ftruncateSync(h.fd, n); }
  close(h) { fs.closeSync(h.fd); }
  remove(name) { try { fs.unlinkSync(name); return 0; } catch (e) { return DiskFiles.error(e); } }
  exists(name) { try { return !fs.statSync(name).isDirectory(); } catch (e) { return false; } }
}

function output(fd, bytes) {
  let n = 0;
  while (n < bytes.length) {
    try { n += fs.writeSync(fd, bytes, n); } catch (e) { if (e.code !== 'EAGAIN') throw e; }
  }
}

function input(n) {
  const b = Buffer.alloc(n);
  for (;;) {
    try { return b.subarray(0, fs.readSync(0, b, 0, n, null)); } catch (e) {
      if (e.code === 'EOF') return b.subarray(0, 0);
      if (e.code !== 'EAGAIN') throw e;
    }
  }
}

const [file, ...args] = process.argv.slice(2);
if (!file) {
  console.error('usage: node run.js program.wasm [arguments]');
  process.exit(2);
}
const program = new EnforProgram({
  files: new DiskFiles(), stdout: b => output(1, b), stderr: b => output(2, b), stdin: input,
  terminal: h => require('tty').isatty(h), env: process.env.TZ ? { TZ: process.env.TZ } : {}
});
program.debug = !!process.env.ENFOR_DEBUG;            // show where an error happened
process.exitCode = program.run(new WebAssembly.Module(fs.readFileSync(file)), [file, ...args]);
