// Verify the output of emit.el with node:crypto and, for QR codes, with the
// separate encoder talk/qr.mjs of nelisp-messenger.
// Usage: node independent.mjs RESULTS QR_MODULE
import crypto from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

const [, , results, qrModule] = process.argv;
const {qrMatrix} = await import(pathToFileURL(path.resolve(qrModule)));
const hex = s => Buffer.from(s === '-' ? '' : s, 'hex');
const der = (prefix, key) => Buffer.concat([Buffer.from(prefix, 'hex'), key]);
const count = {gcm: 0, x25519: 0, qr: 0};
let failed = 0;

for (const line of fs.readFileSync(results, 'utf8').split('\n')) {
    const [kind, ...f] = line.split(' ');
    let ok;
    if (kind === 'gcm') {
        const [k, iv, p, a, c, tag] = f.map(hex);
        const enc = crypto.createCipheriv('aes-256-gcm', k, iv);
        enc.setAAD(a);
        const out = Buffer.concat([enc.update(p), enc.final()]);
        ok = out.equals(c) && enc.getAuthTag().equals(tag);
    } else if (kind === 'x25519') {
        const [k, u, shared] = f.map(hex);
        ok = crypto.diffieHellman({
            privateKey: crypto.createPrivateKey({key: der('302e020100300506032b656e04220420', k), format: 'der', type: 'pkcs8'}),
            publicKey: crypto.createPublicKey({key: der('302a300506032b656e032100', u), format: 'der', type: 'spki'}),
        }).equals(shared);
    } else if (kind === 'qr') {
        const m = qrMatrix(hex(f[0]).toString('utf8'));
        ok = !!m && m.map(row => row.map(x => (x ? '1' : '0')).join('')).join('/') === f[1];
    } else continue;
    count[kind]++;
    if (!ok && ++failed < 4) console.log(`differs: ${kind} case ${count[kind]}`);
}
console.log(`independent: gcm ${count.gcm}, x25519 ${count.x25519}, qr ${count.qr}, ${failed} differ`);
process.exit(failed === 0 && count.gcm && count.x25519 && count.qr ? 0 : 1);
