// Runs dist/pwa/app.wasm with the bridge.js that pwa generated, in jsdom,
// and prints the bytes dom writes into each flush (compared with
// `expected`, written by hand). The flush import only records them: what
// the bridge does with STOP_MEDIA (21) is bridge's (bats-lang/bridge#315,
// its tests/dynamic/stop-media, which runs media in Chrome), so the bytes
// here hold whatever bridge the lock names.
import { JSDOM } from 'jsdom';
import { readFileSync, writeFileSync, unlinkSync } from 'node:fs';
import { join } from 'node:path';
import { tmpdir } from 'node:os';

const dom = new JSDOM(
  '<!DOCTYPE html><html><body><div id="bats-root"></div></body></html>',
  { url: 'http://localhost', pretendToBeVisual: true });
global.document = dom.window.document;
global.window = dom.window;

// bridge.js boots itself at its end; keep only loadWASM, with the flush
// import recording each flush's bytes
const src = readFileSync('dist/pwa/bridge.js', 'utf-8');
const boot = src.lastIndexOf("\nconst root = document.getElementById('bats-root');");
if (boot < 0) throw new Error('bridge.js: boot code not found');
const flushImport = '      bats_dom_flush: batsDomFlush,\n';
if (!src.includes(flushImport)) throw new Error('bridge.js: the bats_dom_flush import not found');
const flushes = [];
globalThis.__stopMediaFlushes = flushes;
const recording = '      bats_dom_flush: (bufPtr, len) => globalThis.__stopMediaFlushes.push(' +
  'Array.from(new Uint8Array(instance.exports.memory.buffer, bufPtr, len))),\n';
const tmp = join(tmpdir(), `dom-stop-media-${process.pid}.mjs`);
writeFileSync(tmp, src.slice(0, boot).replace(flushImport, recording) + '\n');
const { loadWASM } = await import(tmp);
unlinkSync(tmp);

await loadWASM(readFileSync('dist/pwa/app.wasm'), document.getElementById('bats-root'), {});

// Each operation here is [code][u16 id length, little endian][id]
const names = { 3: 'REMOVE_CHILDREN', 21: 'STOP_MEDIA' };
console.log(`flushes: ${flushes.length}`);
for (const flush of flushes) {
  console.log(`bytes: ${flush.join(' ')}`);
  let i = 0;
  while (i < flush.length) {
    const code = flush[i];
    if (!(code in names)) throw new Error(`opcode ${code} at ${i}: not one this app writes`);
    const n = flush[i + 1] | (flush[i + 2] << 8);
    console.log(`${names[code]} ${Buffer.from(flush.slice(i + 3, i + 3 + n)).toString()}`);
    i += 3 + n;
  }
}
