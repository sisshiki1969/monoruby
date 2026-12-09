import { resolveTunnelName } from "./core.mjs";
const LE = new Uint8Array(new Uint32Array([1]).buffer)[0] === 1;
function checkLen(name, b, n) {
	if (b.length !== n) throw new RangeError(`${name} must be ${n} bytes, got ${b.length}`);
}
function u32$4(b, i) {
	return (b[i] | b[i + 1] << 8 | b[i + 2] << 16 | b[i + 3] << 24) >>> 0;
}
function put32(b, i, v) {
	b[i] = v;
	b[i + 1] = v >>> 8;
	b[i + 2] = v >>> 16;
	b[i + 3] = v >>> 24;
}
function randomBytes(n) {
	const out = new Uint8Array(n);
	for (let i = 0; i < n; i += 65536) crypto.getRandomValues(out.subarray(i, Math.min(n, i + 65536)));
	return out;
}
function equalBytes(a, b) {
	if (a.length !== b.length) return false;
	let d = 0;
	for (let i = 0; i < a.length; i++) d |= a[i] ^ b[i];
	return d === 0;
}
function concatBytes(...parts) {
	let n = 0;
	for (const p of parts) n += p.length;
	const out = new Uint8Array(n);
	let o = 0;
	for (const p of parts) {
		out.set(p, o);
		o += p.length;
	}
	return out;
}
const ks = /* @__PURE__ */ new Uint32Array(16);
function chachaXor(k, n0, n1, n2, counter, src, dst, dpos) {
	const k0 = k[0], k1 = k[1], k2 = k[2], k3 = k[3], k4 = k[4], k5 = k[5], k6 = k[6], k7 = k[7];
	const len = src.length;
	const aligned = LE && (src.byteOffset & 3 | dst.byteOffset + dpos & 3) === 0;
	const full = len >>> 6;
	const s32 = aligned ? new Uint32Array(src.buffer, src.byteOffset, full * 16) : null;
	const d32 = aligned ? new Uint32Array(dst.buffer, dst.byteOffset + dpos, full * 16) : null;
	let ctr = counter;
	for (let pos = 0, blk = 0; pos < len; pos += 64, blk++) {
		let x0 = 1634760805, x1 = 857760878, x2 = 2036477234, x3 = 1797285236;
		let x4 = k0, x5 = k1, x6 = k2, x7 = k3, x8 = k4, x9 = k5, x10 = k6, x11 = k7;
		let x12 = ctr, x13 = n0, x14 = n1, x15 = n2;
		for (let r = 0; r < 10; r++) {
			x0 = x0 + x4 | 0;
			x12 ^= x0;
			x12 = x12 << 16 | x12 >>> 16;
			x8 = x8 + x12 | 0;
			x4 ^= x8;
			x4 = x4 << 12 | x4 >>> 20;
			x0 = x0 + x4 | 0;
			x12 ^= x0;
			x12 = x12 << 8 | x12 >>> 24;
			x8 = x8 + x12 | 0;
			x4 ^= x8;
			x4 = x4 << 7 | x4 >>> 25;
			x1 = x1 + x5 | 0;
			x13 ^= x1;
			x13 = x13 << 16 | x13 >>> 16;
			x9 = x9 + x13 | 0;
			x5 ^= x9;
			x5 = x5 << 12 | x5 >>> 20;
			x1 = x1 + x5 | 0;
			x13 ^= x1;
			x13 = x13 << 8 | x13 >>> 24;
			x9 = x9 + x13 | 0;
			x5 ^= x9;
			x5 = x5 << 7 | x5 >>> 25;
			x2 = x2 + x6 | 0;
			x14 ^= x2;
			x14 = x14 << 16 | x14 >>> 16;
			x10 = x10 + x14 | 0;
			x6 ^= x10;
			x6 = x6 << 12 | x6 >>> 20;
			x2 = x2 + x6 | 0;
			x14 ^= x2;
			x14 = x14 << 8 | x14 >>> 24;
			x10 = x10 + x14 | 0;
			x6 ^= x10;
			x6 = x6 << 7 | x6 >>> 25;
			x3 = x3 + x7 | 0;
			x15 ^= x3;
			x15 = x15 << 16 | x15 >>> 16;
			x11 = x11 + x15 | 0;
			x7 ^= x11;
			x7 = x7 << 12 | x7 >>> 20;
			x3 = x3 + x7 | 0;
			x15 ^= x3;
			x15 = x15 << 8 | x15 >>> 24;
			x11 = x11 + x15 | 0;
			x7 ^= x11;
			x7 = x7 << 7 | x7 >>> 25;
			x0 = x0 + x5 | 0;
			x15 ^= x0;
			x15 = x15 << 16 | x15 >>> 16;
			x10 = x10 + x15 | 0;
			x5 ^= x10;
			x5 = x5 << 12 | x5 >>> 20;
			x0 = x0 + x5 | 0;
			x15 ^= x0;
			x15 = x15 << 8 | x15 >>> 24;
			x10 = x10 + x15 | 0;
			x5 ^= x10;
			x5 = x5 << 7 | x5 >>> 25;
			x1 = x1 + x6 | 0;
			x12 ^= x1;
			x12 = x12 << 16 | x12 >>> 16;
			x11 = x11 + x12 | 0;
			x6 ^= x11;
			x6 = x6 << 12 | x6 >>> 20;
			x1 = x1 + x6 | 0;
			x12 ^= x1;
			x12 = x12 << 8 | x12 >>> 24;
			x11 = x11 + x12 | 0;
			x6 ^= x11;
			x6 = x6 << 7 | x6 >>> 25;
			x2 = x2 + x7 | 0;
			x13 ^= x2;
			x13 = x13 << 16 | x13 >>> 16;
			x8 = x8 + x13 | 0;
			x7 ^= x8;
			x7 = x7 << 12 | x7 >>> 20;
			x2 = x2 + x7 | 0;
			x13 ^= x2;
			x13 = x13 << 8 | x13 >>> 24;
			x8 = x8 + x13 | 0;
			x7 ^= x8;
			x7 = x7 << 7 | x7 >>> 25;
			x3 = x3 + x4 | 0;
			x14 ^= x3;
			x14 = x14 << 16 | x14 >>> 16;
			x9 = x9 + x14 | 0;
			x4 ^= x9;
			x4 = x4 << 12 | x4 >>> 20;
			x3 = x3 + x4 | 0;
			x14 ^= x3;
			x14 = x14 << 8 | x14 >>> 24;
			x9 = x9 + x14 | 0;
			x4 ^= x9;
			x4 = x4 << 7 | x4 >>> 25;
		}
		x0 = x0 + 1634760805 | 0;
		x1 = x1 + 857760878 | 0;
		x2 = x2 + 2036477234 | 0;
		x3 = x3 + 1797285236 | 0;
		x4 = x4 + k0 | 0;
		x5 = x5 + k1 | 0;
		x6 = x6 + k2 | 0;
		x7 = x7 + k3 | 0;
		x8 = x8 + k4 | 0;
		x9 = x9 + k5 | 0;
		x10 = x10 + k6 | 0;
		x11 = x11 + k7 | 0;
		x12 = x12 + ctr | 0;
		x13 = x13 + n0 | 0;
		x14 = x14 + n1 | 0;
		x15 = x15 + n2 | 0;
		ctr = ctr + 1 >>> 0;
		if (s32 !== null && d32 !== null && blk < full) {
			const w = blk * 16;
			d32[w] = s32[w] ^ x0;
			d32[w + 1] = s32[w + 1] ^ x1;
			d32[w + 2] = s32[w + 2] ^ x2;
			d32[w + 3] = s32[w + 3] ^ x3;
			d32[w + 4] = s32[w + 4] ^ x4;
			d32[w + 5] = s32[w + 5] ^ x5;
			d32[w + 6] = s32[w + 6] ^ x6;
			d32[w + 7] = s32[w + 7] ^ x7;
			d32[w + 8] = s32[w + 8] ^ x8;
			d32[w + 9] = s32[w + 9] ^ x9;
			d32[w + 10] = s32[w + 10] ^ x10;
			d32[w + 11] = s32[w + 11] ^ x11;
			d32[w + 12] = s32[w + 12] ^ x12;
			d32[w + 13] = s32[w + 13] ^ x13;
			d32[w + 14] = s32[w + 14] ^ x14;
			d32[w + 15] = s32[w + 15] ^ x15;
			continue;
		}
		ks[0] = x0;
		ks[1] = x1;
		ks[2] = x2;
		ks[3] = x3;
		ks[4] = x4;
		ks[5] = x5;
		ks[6] = x6;
		ks[7] = x7;
		ks[8] = x8;
		ks[9] = x9;
		ks[10] = x10;
		ks[11] = x11;
		ks[12] = x12;
		ks[13] = x13;
		ks[14] = x14;
		ks[15] = x15;
		const n = Math.min(64, len - pos);
		for (let i = 0; i < n; i++) dst[dpos + pos + i] = src[pos + i] ^ ks[i >>> 2] >>> ((i & 3) << 3);
	}
}
function chachaPolyKey(k, n0, n1, n2) {
	const otk = /* @__PURE__ */ new Uint8Array(32);
	chachaXor(k, n0, n1, n2, 0, otk, otk, 0);
	return otk;
}
function keyWords(key) {
	const k = /* @__PURE__ */ new Uint32Array(8);
	for (let i = 0; i < 8; i++) k[i] = u32$4(key, i * 4);
	return k;
}
function hchacha20(key, inp) {
	const x = /* @__PURE__ */ new Uint32Array(16);
	x[0] = 1634760805;
	x[1] = 857760878;
	x[2] = 2036477234;
	x[3] = 1797285236;
	for (let i = 0; i < 8; i++) x[4 + i] = u32$4(key, i * 4);
	for (let i = 0; i < 4; i++) x[12 + i] = u32$4(inp, i * 4);
	const qr = (a, b, c, d) => {
		let xa = x[a], xb = x[b], xc = x[c], xd = x[d];
		xa = xa + xb | 0;
		xd ^= xa;
		xd = xd << 16 | xd >>> 16;
		xc = xc + xd | 0;
		xb ^= xc;
		xb = xb << 12 | xb >>> 20;
		xa = xa + xb | 0;
		xd ^= xa;
		xd = xd << 8 | xd >>> 24;
		xc = xc + xd | 0;
		xb ^= xc;
		xb = xb << 7 | xb >>> 25;
		x[a] = xa;
		x[b] = xb;
		x[c] = xc;
		x[d] = xd;
	};
	for (let r = 0; r < 10; r++) {
		qr(0, 4, 8, 12);
		qr(1, 5, 9, 13);
		qr(2, 6, 10, 14);
		qr(3, 7, 11, 15);
		qr(0, 5, 10, 15);
		qr(1, 6, 11, 12);
		qr(2, 7, 8, 13);
		qr(3, 4, 9, 14);
	}
	const out = /* @__PURE__ */ new Uint32Array(8);
	for (let i = 0; i < 4; i++) {
		out[i] = x[i];
		out[4 + i] = x[12 + i];
	}
	return out;
}
const ZERO16 = /* @__PURE__ */ new Uint8Array(16);
var Poly1305 = class {
	r = /* @__PURE__ */ new Int32Array(10);
	h = /* @__PURE__ */ new Int32Array(10);
	pad = /* @__PURE__ */ new Int32Array(8);
	buf = /* @__PURE__ */ new Uint8Array(16);
	left = 0;
	fin = 0;
	constructor(key) {
		const t0 = key[0] | key[1] << 8, t1 = key[2] | key[3] << 8;
		const t2 = key[4] | key[5] << 8, t3 = key[6] | key[7] << 8;
		const t4 = key[8] | key[9] << 8, t5 = key[10] | key[11] << 8;
		const t6 = key[12] | key[13] << 8, t7 = key[14] | key[15] << 8;
		const r = this.r;
		r[0] = t0 & 8191;
		r[1] = (t0 >>> 13 | t1 << 3) & 8191;
		r[2] = (t1 >>> 10 | t2 << 6) & 7939;
		r[3] = (t2 >>> 7 | t3 << 9) & 8191;
		r[4] = (t3 >>> 4 | t4 << 12) & 255;
		r[5] = t4 >>> 1 & 8190;
		r[6] = (t4 >>> 14 | t5 << 2) & 8191;
		r[7] = (t5 >>> 11 | t6 << 5) & 8065;
		r[8] = (t6 >>> 8 | t7 << 8) & 8191;
		r[9] = t7 >>> 5 & 127;
		for (let i = 0; i < 8; i++) this.pad[i] = key[16 + 2 * i] | key[17 + 2 * i] << 8;
	}
	blocks(m, pos, bytes) {
		const hibit = this.fin ? 0 : 2048;
		const R = this.r, H = this.h;
		const r0 = R[0], r1 = R[1], r2 = R[2], r3 = R[3], r4 = R[4];
		const r5 = R[5], r6 = R[6], r7 = R[7], r8 = R[8], r9 = R[9];
		const s1 = 5 * r1, s2 = 5 * r2, s3 = 5 * r3, s4 = 5 * r4, s5 = 5 * r5;
		const s6 = 5 * r6, s7 = 5 * r7, s8 = 5 * r8, s9 = 5 * r9;
		let h0 = H[0], h1 = H[1], h2 = H[2], h3 = H[3], h4 = H[4];
		let h5 = H[5], h6 = H[6], h7 = H[7], h8 = H[8], h9 = H[9];
		while (bytes >= 16) {
			const t0 = m[pos] | m[pos + 1] << 8, t1 = m[pos + 2] | m[pos + 3] << 8;
			const t2 = m[pos + 4] | m[pos + 5] << 8, t3 = m[pos + 6] | m[pos + 7] << 8;
			const t4 = m[pos + 8] | m[pos + 9] << 8, t5 = m[pos + 10] | m[pos + 11] << 8;
			const t6 = m[pos + 12] | m[pos + 13] << 8, t7 = m[pos + 14] | m[pos + 15] << 8;
			h0 += t0 & 8191;
			h1 += (t0 >>> 13 | t1 << 3) & 8191;
			h2 += (t1 >>> 10 | t2 << 6) & 8191;
			h3 += (t2 >>> 7 | t3 << 9) & 8191;
			h4 += (t3 >>> 4 | t4 << 12) & 8191;
			h5 += t4 >>> 1 & 8191;
			h6 += (t4 >>> 14 | t5 << 2) & 8191;
			h7 += (t5 >>> 11 | t6 << 5) & 8191;
			h8 += (t6 >>> 8 | t7 << 8) & 8191;
			h9 += t7 >>> 5 | hibit;
			let d0 = h0 * r0 + h1 * s9 + h2 * s8 + h3 * s7 + h4 * s6;
			let c = d0 >>> 13;
			d0 = (d0 & 8191) + h5 * s5 + h6 * s4 + h7 * s3 + h8 * s2 + h9 * s1;
			c += d0 >>> 13;
			d0 &= 8191;
			let d1 = c + h0 * r1 + h1 * r0 + h2 * s9 + h3 * s8 + h4 * s7;
			c = d1 >>> 13;
			d1 = (d1 & 8191) + h5 * s6 + h6 * s5 + h7 * s4 + h8 * s3 + h9 * s2;
			c += d1 >>> 13;
			d1 &= 8191;
			let d2 = c + h0 * r2 + h1 * r1 + h2 * r0 + h3 * s9 + h4 * s8;
			c = d2 >>> 13;
			d2 = (d2 & 8191) + h5 * s7 + h6 * s6 + h7 * s5 + h8 * s4 + h9 * s3;
			c += d2 >>> 13;
			d2 &= 8191;
			let d3 = c + h0 * r3 + h1 * r2 + h2 * r1 + h3 * r0 + h4 * s9;
			c = d3 >>> 13;
			d3 = (d3 & 8191) + h5 * s8 + h6 * s7 + h7 * s6 + h8 * s5 + h9 * s4;
			c += d3 >>> 13;
			d3 &= 8191;
			let d4 = c + h0 * r4 + h1 * r3 + h2 * r2 + h3 * r1 + h4 * r0;
			c = d4 >>> 13;
			d4 = (d4 & 8191) + h5 * s9 + h6 * s8 + h7 * s7 + h8 * s6 + h9 * s5;
			c += d4 >>> 13;
			d4 &= 8191;
			let d5 = c + h0 * r5 + h1 * r4 + h2 * r3 + h3 * r2 + h4 * r1;
			c = d5 >>> 13;
			d5 = (d5 & 8191) + h5 * r0 + h6 * s9 + h7 * s8 + h8 * s7 + h9 * s6;
			c += d5 >>> 13;
			d5 &= 8191;
			let d6 = c + h0 * r6 + h1 * r5 + h2 * r4 + h3 * r3 + h4 * r2;
			c = d6 >>> 13;
			d6 = (d6 & 8191) + h5 * r1 + h6 * r0 + h7 * s9 + h8 * s8 + h9 * s7;
			c += d6 >>> 13;
			d6 &= 8191;
			let d7 = c + h0 * r7 + h1 * r6 + h2 * r5 + h3 * r4 + h4 * r3;
			c = d7 >>> 13;
			d7 = (d7 & 8191) + h5 * r2 + h6 * r1 + h7 * r0 + h8 * s9 + h9 * s8;
			c += d7 >>> 13;
			d7 &= 8191;
			let d8 = c + h0 * r8 + h1 * r7 + h2 * r6 + h3 * r5 + h4 * r4;
			c = d8 >>> 13;
			d8 = (d8 & 8191) + h5 * r3 + h6 * r2 + h7 * r1 + h8 * r0 + h9 * s9;
			c += d8 >>> 13;
			d8 &= 8191;
			let d9 = c + h0 * r9 + h1 * r8 + h2 * r7 + h3 * r6 + h4 * r5;
			c = d9 >>> 13;
			d9 = (d9 & 8191) + h5 * r4 + h6 * r3 + h7 * r2 + h8 * r1 + h9 * r0;
			c += d9 >>> 13;
			d9 &= 8191;
			c = ((c << 2) + c | 0) + d0;
			h0 = c & 8191;
			h1 = d1 + (c >>> 13);
			h2 = d2;
			h3 = d3;
			h4 = d4;
			h5 = d5;
			h6 = d6;
			h7 = d7;
			h8 = d8;
			h9 = d9;
			pos += 16;
			bytes -= 16;
		}
		H[0] = h0;
		H[1] = h1;
		H[2] = h2;
		H[3] = h3;
		H[4] = h4;
		H[5] = h5;
		H[6] = h6;
		H[7] = h7;
		H[8] = h8;
		H[9] = h9;
	}
	update(m, pos = 0, bytes = m.length - pos) {
		if (this.left) {
			const want = Math.min(16 - this.left, bytes);
			for (let i = 0; i < want; i++) this.buf[this.left + i] = m[pos + i];
			this.left += want;
			pos += want;
			bytes -= want;
			if (this.left < 16) return;
			this.blocks(this.buf, 0, 16);
			this.left = 0;
		}
		if (bytes >= 16) {
			const full = bytes & -16;
			this.blocks(m, pos, full);
			pos += full;
			bytes -= full;
		}
		for (let i = 0; i < bytes; i++) this.buf[i] = m[pos + i];
		this.left = bytes;
	}
	finish() {
		if (this.left) {
			this.buf[this.left] = 1;
			this.buf.fill(0, this.left + 1);
			this.fin = 1;
			this.blocks(this.buf, 0, 16);
		}
		const h = this.h;
		for (let pass = 0; pass < 2; pass++) {
			let c = 0;
			for (let i = 0; i < 10; i++) {
				const v = h[i] + c;
				c = v >>> 13;
				h[i] = v & 8191;
			}
			h[0] = h[0] + c * 5;
		}
		const g = /* @__PURE__ */ new Int32Array(10);
		let c = 5;
		for (let i = 0; i < 10; i++) {
			const v = h[i] + c;
			c = v >>> 13;
			g[i] = v & 8191;
		}
		const mask = -c;
		for (let i = 0; i < 10; i++) h[i] = h[i] & ~mask | g[i] & mask;
		const w = [
			(h[0] | h[1] << 13) & 65535,
			(h[1] >>> 3 | h[2] << 10) & 65535,
			(h[2] >>> 6 | h[3] << 7) & 65535,
			(h[3] >>> 9 | h[4] << 4) & 65535,
			(h[4] >>> 12 | h[5] << 1 | h[6] << 14) & 65535,
			(h[6] >>> 2 | h[7] << 11) & 65535,
			(h[7] >>> 5 | h[8] << 8) & 65535,
			(h[8] >>> 8 | h[9] << 5) & 65535
		];
		const mac = /* @__PURE__ */ new Uint8Array(16);
		let f = 0;
		for (let i = 0; i < 8; i++) {
			f = w[i] + this.pad[i] + (f >>> 16);
			mac[2 * i] = f;
			mac[2 * i + 1] = f >>> 8;
		}
		return mac;
	}
};
function aeadTag(otk, aad, ct, ctPos, ctLen) {
	const p = new Poly1305(otk);
	p.update(aad);
	if (aad.length & 15) p.update(ZERO16, 0, 16 - (aad.length & 15));
	p.update(ct, ctPos, ctLen);
	if (ctLen & 15) p.update(ZERO16, 0, 16 - (ctLen & 15));
	const lens = /* @__PURE__ */ new Uint8Array(16);
	put32(lens, 0, aad.length);
	put32(lens, 4, Math.floor(aad.length / 2 ** 32));
	put32(lens, 8, ctLen);
	put32(lens, 12, Math.floor(ctLen / 2 ** 32));
	p.update(lens);
	return p.finish();
}
const EMPTY$3 = /* @__PURE__ */ new Uint8Array(0);
function aeadSeal(k, n0, n1, n2, plaintext, aad) {
	const len = plaintext.length;
	const out = new Uint8Array(len + 16);
	chachaXor(k, n0, n1, n2, 1, plaintext, out, 0);
	out.set(aeadTag(chachaPolyKey(k, n0, n1, n2), aad, out, 0, len), len);
	return out;
}
function aeadOpen(k, n0, n1, n2, sealed, aad) {
	if (sealed.length < 16) return null;
	const len = sealed.length - 16;
	if (!equalBytes(aeadTag(chachaPolyKey(k, n0, n1, n2), aad, sealed, 0, len), sealed.subarray(len))) return null;
	const out = new Uint8Array(len);
	chachaXor(k, n0, n1, n2, 1, sealed.subarray(0, len), out, 0);
	return out;
}
function chacha20poly1305Seal(key, nonce, plaintext, aad = EMPTY$3) {
	checkLen("key", key, 32);
	checkLen("nonce", nonce, 12);
	return aeadSeal(keyWords(key), u32$4(nonce, 0), u32$4(nonce, 4), u32$4(nonce, 8), plaintext, aad);
}
function chacha20poly1305Open(key, nonce, sealed, aad = EMPTY$3) {
	checkLen("key", key, 32);
	checkLen("nonce", nonce, 12);
	return aeadOpen(keyWords(key), u32$4(nonce, 0), u32$4(nonce, 4), u32$4(nonce, 8), sealed, aad);
}
function xchacha20poly1305Seal(key, nonce, plaintext, aad = EMPTY$3) {
	checkLen("key", key, 32);
	checkLen("nonce", nonce, 24);
	return aeadSeal(hchacha20(key, nonce), 0, u32$4(nonce, 16), u32$4(nonce, 20), plaintext, aad);
}
function xchacha20poly1305Open(key, nonce, sealed, aad = EMPTY$3) {
	checkLen("key", key, 32);
	checkLen("nonce", nonce, 24);
	return aeadOpen(hchacha20(key, nonce), 0, u32$4(nonce, 16), u32$4(nonce, 20), sealed, aad);
}
const B2S_IV = new Uint32Array([
	1779033703,
	3144134277,
	1013904242,
	2773480762,
	1359893119,
	2600822924,
	528734635,
	1541459225
]);
const SIGMA = new Uint8Array([
	0,
	1,
	2,
	3,
	4,
	5,
	6,
	7,
	8,
	9,
	10,
	11,
	12,
	13,
	14,
	15,
	14,
	10,
	4,
	8,
	9,
	15,
	13,
	6,
	1,
	12,
	0,
	2,
	11,
	7,
	5,
	3,
	11,
	8,
	12,
	0,
	5,
	2,
	15,
	13,
	10,
	14,
	3,
	6,
	7,
	1,
	9,
	4,
	7,
	9,
	3,
	1,
	13,
	12,
	11,
	14,
	2,
	6,
	5,
	10,
	4,
	0,
	15,
	8,
	9,
	0,
	5,
	7,
	2,
	4,
	10,
	15,
	14,
	1,
	11,
	12,
	6,
	8,
	3,
	13,
	2,
	12,
	6,
	10,
	0,
	11,
	8,
	3,
	4,
	13,
	7,
	5,
	15,
	14,
	1,
	9,
	12,
	5,
	1,
	15,
	14,
	13,
	4,
	10,
	0,
	7,
	6,
	3,
	9,
	2,
	8,
	11,
	13,
	11,
	7,
	14,
	12,
	1,
	3,
	9,
	5,
	0,
	15,
	4,
	8,
	6,
	2,
	10,
	6,
	15,
	14,
	9,
	11,
	3,
	0,
	8,
	12,
	2,
	13,
	7,
	1,
	4,
	10,
	5,
	10,
	2,
	8,
	4,
	7,
	6,
	1,
	5,
	15,
	11,
	9,
	14,
	3,
	12,
	13,
	0
]);
const b2v = /* @__PURE__ */ new Uint32Array(16);
const b2m = /* @__PURE__ */ new Uint32Array(16);
function b2g(a, b, c, d, x, y) {
	const v = b2v;
	let va = v[a], vb = v[b], vc = v[c], vd = v[d];
	va = va + vb + x | 0;
	vd ^= va;
	vd = vd >>> 16 | vd << 16;
	vc = vc + vd | 0;
	vb ^= vc;
	vb = vb >>> 12 | vb << 20;
	va = va + vb + y | 0;
	vd ^= va;
	vd = vd >>> 8 | vd << 24;
	vc = vc + vd | 0;
	vb ^= vc;
	vb = vb >>> 7 | vb << 25;
	v[a] = va;
	v[b] = vb;
	v[c] = vc;
	v[d] = vd;
}
var Blake2s = class {
	h = /* @__PURE__ */ new Uint32Array(8);
	buf = /* @__PURE__ */ new Uint8Array(64);
	fill = 0;
	t = 0;
	outLen;
	constructor(outLen, key) {
		if (!(outLen >= 1 && outLen <= 32)) throw new RangeError("blake2s output length must be 1..32");
		const keyLen = key ? key.length : 0;
		if (keyLen > 32) throw new RangeError("blake2s key must be at most 32 bytes");
		this.outLen = outLen;
		this.h.set(B2S_IV);
		this.h[0] = this.h[0] ^ 16842752 ^ keyLen << 8 ^ outLen;
		if (key && keyLen) {
			this.buf.set(key);
			this.fill = 64;
		}
	}
	compress(last) {
		const v = b2v, m = b2m, h = this.h, buf = this.buf;
		for (let i = 0; i < 16; i++) m[i] = u32$4(buf, i * 4);
		for (let i = 0; i < 8; i++) {
			v[i] = h[i];
			v[i + 8] = B2S_IV[i];
		}
		v[12] = v[12] ^ this.t >>> 0;
		v[13] = v[13] ^ Math.floor(this.t / 2 ** 32);
		if (last) v[14] = ~v[14];
		for (let r = 0; r < 10; r++) {
			const s = r * 16;
			b2g(0, 4, 8, 12, m[SIGMA[s]], m[SIGMA[s + 1]]);
			b2g(1, 5, 9, 13, m[SIGMA[s + 2]], m[SIGMA[s + 3]]);
			b2g(2, 6, 10, 14, m[SIGMA[s + 4]], m[SIGMA[s + 5]]);
			b2g(3, 7, 11, 15, m[SIGMA[s + 6]], m[SIGMA[s + 7]]);
			b2g(0, 5, 10, 15, m[SIGMA[s + 8]], m[SIGMA[s + 9]]);
			b2g(1, 6, 11, 12, m[SIGMA[s + 10]], m[SIGMA[s + 11]]);
			b2g(2, 7, 8, 13, m[SIGMA[s + 12]], m[SIGMA[s + 13]]);
			b2g(3, 4, 9, 14, m[SIGMA[s + 14]], m[SIGMA[s + 15]]);
		}
		for (let i = 0; i < 8; i++) h[i] = h[i] ^ v[i] ^ v[i + 8];
	}
	update(data) {
		let pos = 0;
		const len = data.length;
		while (pos < len) {
			if (this.fill === 64) {
				this.t += 64;
				this.compress(false);
				this.fill = 0;
			}
			const n = Math.min(64 - this.fill, len - pos);
			this.buf.set(data.subarray(pos, pos + n), this.fill);
			this.fill += n;
			pos += n;
		}
	}
	digest() {
		this.t += this.fill;
		this.buf.fill(0, this.fill);
		this.compress(true);
		const full = /* @__PURE__ */ new Uint8Array(32);
		for (let i = 0; i < 8; i++) put32(full, i * 4, this.h[i]);
		return full.slice(0, this.outLen);
	}
};
function blake2s(data, outLen = 32, key) {
	const b = new Blake2s(outLen, key);
	if (Array.isArray(data)) for (const d of data) b.update(d);
	else b.update(data);
	return b.digest();
}
function hmacBlake2s(key, data) {
	const k = /* @__PURE__ */ new Uint8Array(64);
	k.set(key.length > 64 ? blake2s(key) : key);
	const ipad = /* @__PURE__ */ new Uint8Array(64), opad = /* @__PURE__ */ new Uint8Array(64);
	for (let i = 0; i < 64; i++) {
		ipad[i] = k[i] ^ 54;
		opad[i] = k[i] ^ 92;
	}
	const inner = new Blake2s(32);
	inner.update(ipad);
	if (Array.isArray(data)) for (const d of data) inner.update(d);
	else inner.update(data);
	const outer = new Blake2s(32);
	outer.update(opad);
	outer.update(inner.digest());
	return outer.digest();
}
function hkdfBlake2s(chainingKey, ikm, outputs) {
	const prk = hmacBlake2s(chainingKey, ikm);
	const out = [];
	let prev = EMPTY$3;
	for (let i = 1; i <= outputs; i++) {
		prev = hmacBlake2s(prk, [prev, new Uint8Array([i])]);
		out.push(prev);
	}
	return out;
}
const gf = (init) => {
	const r = /* @__PURE__ */ new Float64Array(16);
	if (init) r.set(init);
	return r;
};
const prod = /* @__PURE__ */ new Float64Array(31);
const A24 = gf([56129, 1]);
function carry(o) {
	let c = 0;
	for (let i = 0; i < 16; i++) {
		const v = o[i] + c;
		c = Math.floor(v / 65536);
		o[i] = v - c * 65536;
	}
	o[0] = o[0] + 38 * c;
}
function cswap(p, q, b) {
	const m = -b;
	for (let i = 0; i < 16; i++) {
		const t = m & (p[i] ^ q[i]);
		p[i] = p[i] ^ t;
		q[i] = q[i] ^ t;
	}
}
function fadd(o, a, b) {
	for (let i = 0; i < 16; i++) o[i] = a[i] + b[i];
}
function fsub(o, a, b) {
	for (let i = 0; i < 16; i++) o[i] = a[i] - b[i];
}
function fmul(o, a, b) {
	const t = prod;
	t.fill(0);
	for (let i = 0; i < 16; i++) {
		const ai = a[i];
		for (let j = 0; j < 16; j++) t[i + j] = t[i + j] + ai * b[j];
	}
	for (let i = 0; i < 15; i++) o[i] = t[i] + 38 * t[i + 16];
	o[15] = t[15];
	carry(o);
	carry(o);
}
function finv(o, z) {
	const c = gf();
	c.set(z);
	for (let a = 253; a >= 0; a--) {
		fmul(c, c, c);
		if (a !== 2 && a !== 4) fmul(c, c, z);
	}
	o.set(c);
}
function pack(out, n) {
	const t = gf(), m = gf();
	t.set(n);
	carry(t);
	carry(t);
	carry(t);
	for (let j = 0; j < 2; j++) {
		m[0] = t[0] - 65517;
		for (let i = 1; i < 15; i++) {
			m[i] = t[i] - 65535 - (m[i - 1] >> 16 & 1);
			m[i - 1] = m[i - 1] & 65535;
		}
		m[15] = t[15] - 32767 - (m[14] >> 16 & 1);
		const b = m[15] >> 16 & 1;
		m[14] = m[14] & 65535;
		cswap(t, m, 1 - b);
	}
	for (let i = 0; i < 16; i++) {
		out[2 * i] = t[i];
		out[2 * i + 1] = t[i] >> 8;
	}
}
function x25519(priv, pub) {
	checkLen("private key", priv, 32);
	checkLen("public key", pub, 32);
	const k = priv.slice();
	k[0] = k[0] & 248;
	k[31] = k[31] & 127 | 64;
	const x1 = gf();
	for (let i = 0; i < 16; i++) x1[i] = pub[2 * i] | pub[2 * i + 1] << 8;
	x1[15] = x1[15] & 32767;
	const x2 = gf([1]), z2 = gf(), x3 = gf(), z3 = gf([1]);
	x3.set(x1);
	const a = gf(), aa = gf(), b = gf(), bb = gf(), e = gf(), c = gf(), d = gf(), da = gf(), cb = gf();
	let swap = 0;
	for (let t = 254; t >= 0; t--) {
		const kt = k[t >>> 3] >>> (t & 7) & 1;
		swap ^= kt;
		cswap(x2, x3, swap);
		cswap(z2, z3, swap);
		swap = kt;
		fadd(a, x2, z2);
		fmul(aa, a, a);
		fsub(b, x2, z2);
		fmul(bb, b, b);
		fsub(e, aa, bb);
		fadd(c, x3, z3);
		fsub(d, x3, z3);
		fmul(da, d, a);
		fmul(cb, c, b);
		fadd(x3, da, cb);
		fmul(x3, x3, x3);
		fsub(z3, da, cb);
		fmul(z3, z3, z3);
		fmul(z3, z3, x1);
		fmul(x2, aa, bb);
		fmul(z2, A24, e);
		fadd(z2, z2, aa);
		fmul(z2, z2, e);
	}
	cswap(x2, x3, swap);
	cswap(z2, z3, swap);
	finv(z2, z2);
	fmul(x2, x2, z2);
	const out = /* @__PURE__ */ new Uint8Array(32);
	pack(out, x2);
	return out;
}
const BASEPOINT = /* @__PURE__ */ new Uint8Array(32);
BASEPOINT[0] = 9;
function x25519Public(priv) {
	return x25519(priv, BASEPOINT);
}
const SIGMA_W = [
	1634760805,
	857760878,
	2036477234,
	1797285236
];
function salsaCore(out, k, i0, i1, i2, i3, hsalsa) {
	const j0 = SIGMA_W[0], j1 = k[0], j2 = k[1], j3 = k[2], j4 = k[3], j5 = SIGMA_W[1], j6 = i0, j7 = i1;
	const j8 = i2, j9 = i3, j10 = SIGMA_W[2], j11 = k[4], j12 = k[5], j13 = k[6], j14 = k[7], j15 = SIGMA_W[3];
	let x0 = j0, x1 = j1, x2 = j2, x3 = j3, x4 = j4, x5 = j5, x6 = j6, x7 = j7;
	let x8 = j8, x9 = j9, x10 = j10, x11 = j11, x12 = j12, x13 = j13, x14 = j14, x15 = j15;
	let u;
	for (let r = 0; r < 10; r++) {
		u = x0 + x12 | 0;
		x4 ^= u << 7 | u >>> 25;
		u = x4 + x0 | 0;
		x8 ^= u << 9 | u >>> 23;
		u = x8 + x4 | 0;
		x12 ^= u << 13 | u >>> 19;
		u = x12 + x8 | 0;
		x0 ^= u << 18 | u >>> 14;
		u = x5 + x1 | 0;
		x9 ^= u << 7 | u >>> 25;
		u = x9 + x5 | 0;
		x13 ^= u << 9 | u >>> 23;
		u = x13 + x9 | 0;
		x1 ^= u << 13 | u >>> 19;
		u = x1 + x13 | 0;
		x5 ^= u << 18 | u >>> 14;
		u = x10 + x6 | 0;
		x14 ^= u << 7 | u >>> 25;
		u = x14 + x10 | 0;
		x2 ^= u << 9 | u >>> 23;
		u = x2 + x14 | 0;
		x6 ^= u << 13 | u >>> 19;
		u = x6 + x2 | 0;
		x10 ^= u << 18 | u >>> 14;
		u = x15 + x11 | 0;
		x3 ^= u << 7 | u >>> 25;
		u = x3 + x15 | 0;
		x7 ^= u << 9 | u >>> 23;
		u = x7 + x3 | 0;
		x11 ^= u << 13 | u >>> 19;
		u = x11 + x7 | 0;
		x15 ^= u << 18 | u >>> 14;
		u = x0 + x3 | 0;
		x1 ^= u << 7 | u >>> 25;
		u = x1 + x0 | 0;
		x2 ^= u << 9 | u >>> 23;
		u = x2 + x1 | 0;
		x3 ^= u << 13 | u >>> 19;
		u = x3 + x2 | 0;
		x0 ^= u << 18 | u >>> 14;
		u = x5 + x4 | 0;
		x6 ^= u << 7 | u >>> 25;
		u = x6 + x5 | 0;
		x7 ^= u << 9 | u >>> 23;
		u = x7 + x6 | 0;
		x4 ^= u << 13 | u >>> 19;
		u = x4 + x7 | 0;
		x5 ^= u << 18 | u >>> 14;
		u = x10 + x9 | 0;
		x11 ^= u << 7 | u >>> 25;
		u = x11 + x10 | 0;
		x8 ^= u << 9 | u >>> 23;
		u = x8 + x11 | 0;
		x9 ^= u << 13 | u >>> 19;
		u = x9 + x8 | 0;
		x10 ^= u << 18 | u >>> 14;
		u = x15 + x14 | 0;
		x12 ^= u << 7 | u >>> 25;
		u = x12 + x15 | 0;
		x13 ^= u << 9 | u >>> 23;
		u = x13 + x12 | 0;
		x14 ^= u << 13 | u >>> 19;
		u = x14 + x13 | 0;
		x15 ^= u << 18 | u >>> 14;
	}
	if (hsalsa) {
		out[0] = x0;
		out[1] = x5;
		out[2] = x10;
		out[3] = x15;
		out[4] = x6;
		out[5] = x7;
		out[6] = x8;
		out[7] = x9;
		return;
	}
	out[0] = x0 + j0;
	out[1] = x1 + j1;
	out[2] = x2 + j2;
	out[3] = x3 + j3;
	out[4] = x4 + j4;
	out[5] = x5 + j5;
	out[6] = x6 + j6;
	out[7] = x7 + j7;
	out[8] = x8 + j8;
	out[9] = x9 + j9;
	out[10] = x10 + j10;
	out[11] = x11 + j11;
	out[12] = x12 + j12;
	out[13] = x13 + j13;
	out[14] = x14 + j14;
	out[15] = x15 + j15;
}
function hsalsa20(k, inp) {
	const out = /* @__PURE__ */ new Uint32Array(8);
	salsaCore(out, k, u32$4(inp, 0), u32$4(inp, 4), u32$4(inp, 8), u32$4(inp, 12), true);
	return out;
}
function xsalsa20(shared, nonce, src, dst, dpos) {
	const sub = hsalsa20(keyWords(shared), nonce);
	const n0 = u32$4(nonce, 16), n1 = u32$4(nonce, 20);
	const block = /* @__PURE__ */ new Uint32Array(16);
	const otk = /* @__PURE__ */ new Uint8Array(32);
	const len = src.length;
	for (let s = 0, ctr = 0; s < len + 32; s += 64, ctr++) {
		salsaCore(block, sub, n0, n1, ctr >>> 0, Math.floor(ctr / 2 ** 32), false);
		for (let i = 0; i < 64; i++) {
			const p = s + i;
			const kb = block[i >>> 2] >>> ((i & 3) << 3) & 255;
			if (p < 32) otk[p] = kb;
			else if (p - 32 < len) dst[dpos + p - 32] = src[p - 32] ^ kb;
			else break;
		}
	}
	return otk;
}
const ZERO_NONCE16 = /* @__PURE__ */ new Uint8Array(16);
function naclBoxBeforeNm(peerPub, priv) {
	const k = hsalsa20(keyWords(x25519(priv, peerPub)), ZERO_NONCE16);
	const out = /* @__PURE__ */ new Uint8Array(32);
	for (let i = 0; i < 8; i++) put32(out, i * 4, k[i]);
	return out;
}
function naclBoxSealAfterNm(shared, nonce, msg) {
	checkLen("key", shared, 32);
	checkLen("nonce", nonce, 24);
	const out = new Uint8Array(msg.length + 16);
	const p = new Poly1305(xsalsa20(shared, nonce, msg, out, 16));
	p.update(out, 16);
	out.set(p.finish(), 0);
	return out;
}
function naclBoxOpenAfterNm(shared, nonce, boxed) {
	checkLen("key", shared, 32);
	checkLen("nonce", nonce, 24);
	if (boxed.length < 16) return null;
	const ct = boxed.subarray(16);
	const out = new Uint8Array(ct.length);
	const p = new Poly1305(xsalsa20(shared, nonce, ct, out, 0));
	p.update(ct);
	if (!equalBytes(p.finish(), boxed.subarray(0, 16))) return null;
	return out;
}
const NOISE_PROTOCOL_NAME = "Noise_IK_25519_ChaChaPoly_BLAKE2s";
const NOISE_PROLOGUE_PREFIX = "Tailscale Control Protocol v";
const CONTROL_SUBPROTOCOL = "tailscale-control-protocol";
const HANDSHAKE_PARAM = "X-Tailscale-Handshake";
const MAX_PLAINTEXT_SIZE = 4077;
const EARLY_MAGIC = [
	255,
	255,
	255,
	84,
	83
];
const textEncoder$2 = new TextEncoder();
const textDecoder$2 = new TextDecoder();
const EMPTY$2 = /* @__PURE__ */ new Uint8Array(0);
var NoiseError = class extends Error {
	name = "NoiseError";
};
var NoiseCipher = class {
	#key;
	#n = 0;
	constructor(key) {
		this.#key = key;
	}
	get counter() {
		return this.#n;
	}
	#nonce() {
		const nonce = /* @__PURE__ */ new Uint8Array(12);
		let n = this.#n++;
		for (let i = 11; i >= 4 && n > 0; i--) {
			nonce[i] = n % 256;
			n = Math.floor(n / 256);
		}
		return nonce;
	}
	seal(plaintext) {
		return chacha20poly1305Seal(this.#key, this.#nonce(), plaintext);
	}
	open(ciphertext) {
		const pt = chacha20poly1305Open(this.#key, this.#nonce(), ciphertext);
		if (!pt) throw new NoiseError("noise: record failed to decrypt");
		return pt;
	}
};
var SymmetricState = class {
	h;
	ck;
	constructor() {
		this.h = blake2s(textEncoder$2.encode(NOISE_PROTOCOL_NAME));
		this.ck = this.h;
	}
	mixHash(data) {
		this.h = blake2s([this.h, data]);
	}
	mixDH(priv, pub) {
		const dh = x25519(priv, pub);
		if (dh.every((b) => b === 0)) throw new NoiseError("noise: low-order public key");
		const [ck, k] = hkdfBlake2s(this.ck, dh, 2);
		this.ck = ck;
		return k;
	}
	encryptAndHash(key, plaintext) {
		const ct = chacha20poly1305Seal(key, /* @__PURE__ */ new Uint8Array(12), plaintext, this.h);
		this.mixHash(ct);
		return ct;
	}
	decryptAndHash(key, ciphertext) {
		const pt = chacha20poly1305Open(key, /* @__PURE__ */ new Uint8Array(12), ciphertext, this.h);
		if (!pt) throw new NoiseError("noise: handshake response failed to decrypt");
		this.mixHash(ciphertext);
		return pt;
	}
	split() {
		const [k1, k2] = hkdfBlake2s(this.ck, EMPTY$2, 2);
		return [k1, k2];
	}
};
function noiseClientHandshake(machinePrivateKey, controlPublicKey, protocolVersion, ephemeralPrivateKey = randomBytes(32)) {
	const s = new SymmetricState();
	s.mixHash(textEncoder$2.encode(NOISE_PROLOGUE_PREFIX + protocolVersion));
	s.mixHash(controlPublicKey);
	const init = /* @__PURE__ */ new Uint8Array(101);
	init[0] = protocolVersion >> 8 & 255;
	init[1] = protocolVersion & 255;
	init[2] = 1;
	init[3] = 0;
	init[4] = 96;
	const ephPub = x25519Public(ephemeralPrivateKey);
	init.set(ephPub, 5);
	s.mixHash(ephPub);
	let k = s.mixDH(ephemeralPrivateKey, controlPublicKey);
	init.set(s.encryptAndHash(k, x25519Public(machinePrivateKey)), 37);
	k = s.mixDH(machinePrivateKey, controlPublicKey);
	init.set(s.encryptAndHash(k, EMPTY$2), 85);
	let used = false;
	return {
		initiation: init,
		finish(resp) {
			if (used) throw new NoiseError("noise: handshake already finished");
			used = true;
			if (resp.length < 3) throw new NoiseError("noise: short handshake response");
			if (resp[0] === 3) {
				const len = resp[1] << 8 | resp[2];
				throw new NoiseError(`noise: server error: ${textDecoder$2.decode(resp.subarray(3, 3 + len))}`);
			}
			if (resp[0] !== 2) throw new NoiseError(`noise: unexpected handshake message type ${resp[0]}`);
			const len = resp[1] << 8 | resp[2];
			if (len !== 48 || resp.length < 51) throw new NoiseError(`noise: wrong response length ${len}`);
			const re = resp.subarray(3, 35);
			s.mixHash(re);
			s.mixDH(ephemeralPrivateKey, re);
			const k2 = s.mixDH(machinePrivateKey, re);
			s.decryptAndHash(k2, resp.subarray(35, 51));
			const [tx, rx] = s.split();
			return {
				tx: new NoiseCipher(tx),
				rx: new NoiseCipher(rx),
				handshakeHash: s.h
			};
		}
	};
}
function sealRecords(tx, data) {
	const parts = [];
	for (let off = 0; off < data.length; off += MAX_PLAINTEXT_SIZE) {
		const ct = tx.seal(data.subarray(off, off + MAX_PLAINTEXT_SIZE));
		const hdr = Uint8Array.of(4, ct.length >> 8, ct.length & 255);
		parts.push(hdr, ct);
	}
	return parts.length === 2 ? concatBytes(parts[0], parts[1]) : concatBytes(...parts);
}
var NoiseFrameReader = class {
	#buf = EMPTY$2;
	push(chunk) {
		this.#buf = this.#buf.length ? concatBytes(this.#buf, chunk) : chunk;
	}
	get buffered() {
		return this.#buf.length;
	}
	next() {
		const b = this.#buf;
		if (b.length < 3) return null;
		const total = 3 + (b[1] << 8 | b[2]);
		if (total > 4096) throw new NoiseError(`noise: message of ${total} bytes`);
		if (b.length < total) return null;
		const msg = b.subarray(0, total);
		this.#buf = b.length === total ? EMPTY$2 : b.subarray(total);
		return msg;
	}
};
var NoiseConn = class {
	#ws;
	#tx;
	#rx;
	#reader;
	#ondata = null;
	#pending = [];
	#closed = false;
	#head = EMPTY$2;
	#earlyResolve;
	#earlyReject;
	earlyPayload;
	handshakeHash;
	protocolVersion;
	onclose = null;
	constructor(ws, keys, reader, protocolVersion) {
		this.#ws = ws;
		this.#tx = keys.tx;
		this.#rx = keys.rx;
		this.#reader = reader;
		this.handshakeHash = keys.handshakeHash;
		this.protocolVersion = protocolVersion;
		this.earlyPayload = new Promise((resolve, reject) => {
			this.#earlyResolve = resolve;
			this.#earlyReject = reject;
		});
		this.earlyPayload.catch(() => {});
		ws.onmessage = (ev) => this.#onMessage(ev.data);
		ws.onclose = (ev) => this.#end(new NoiseError(`noise: WebSocket closed (${ev.code}${ev.reason ? " " + ev.reason : ""})`));
		ws.onerror = () => this.#end(new NoiseError("noise: WebSocket error"));
	}
	set ondata(fn) {
		this.#ondata = fn;
		if (fn && this.#pending.length) {
			const p = this.#pending;
			this.#pending = [];
			for (const d of p) fn(d);
		}
	}
	get ondata() {
		return this.#ondata;
	}
	get closed() {
		return this.#closed;
	}
	drain() {
		this.#process();
	}
	write(data) {
		if (this.#closed) return;
		if (!data.length) return;
		this.#ws.send(sealRecords(this.#tx, data));
	}
	close() {
		if (this.#closed) return;
		this.#closed = true;
		this.#earlyReject(new NoiseError("noise: closed"));
		try {
			this.#ws.close(1e3);
		} catch {}
		this.onclose?.();
	}
	#onMessage(data) {
		if (this.#closed) return;
		const bytes = toBytes(data);
		if (!bytes) return;
		this.#reader.push(bytes);
		this.#process();
	}
	#process() {
		try {
			for (let msg = this.#reader.next(); msg && !this.#closed; msg = this.#reader.next()) {
				if (msg[0] !== 4) throw new NoiseError(`noise: unexpected message type ${msg[0]}`);
				this.#plaintext(this.#rx.open(msg.subarray(3)));
			}
		} catch (e) {
			this.#end(e);
		}
	}
	#plaintext(pt) {
		if (this.#head) {
			const head = this.#head.length ? concatBytes(this.#head, pt) : pt;
			if (head.length < 9) {
				this.#head = head;
				return;
			}
			if (!EARLY_MAGIC.every((b, i) => head[i] === b)) {
				this.#head = null;
				this.#earlyResolve(null);
				this.#deliver(head);
				return;
			}
			const len = (head[5] << 24 | head[6] << 16 | head[7] << 8 | head[8]) >>> 0;
			if (len > 10 << 20) throw new NoiseError("noise: early payload too large");
			if (head.length < 9 + len) {
				this.#head = head;
				return;
			}
			this.#head = null;
			let payload;
			try {
				payload = JSON.parse(textDecoder$2.decode(head.subarray(9, 9 + len)));
			} catch {
				throw new NoiseError("noise: bad early payload");
			}
			this.#earlyResolve(payload);
			if (head.length > 9 + len) this.#deliver(head.subarray(9 + len));
			return;
		}
		this.#deliver(pt);
	}
	#deliver(data) {
		if (this.#ondata) this.#ondata(data);
		else this.#pending.push(data);
	}
	#end(err) {
		if (this.#closed) return;
		this.#closed = true;
		this.#earlyReject(err);
		try {
			this.#ws.close();
		} catch {}
		this.onclose?.(err);
	}
};
function dialNoise(opts) {
	const WS = opts.WebSocket ?? globalThis.WebSocket;
	if (!WS) return Promise.reject(new NoiseError("noise: no WebSocket implementation"));
	if (opts.signal?.aborted) return Promise.reject(opts.signal.reason);
	const hs = noiseClientHandshake(opts.machinePrivateKey, opts.controlPublicKey, opts.protocolVersion);
	const url = new URL(opts.url);
	url.searchParams.set(HANDSHAKE_PARAM, base64(hs.initiation));
	return new Promise((resolve, reject) => {
		let ws;
		try {
			ws = new WS(url.toString(), [CONTROL_SUBPROTOCOL]);
		} catch (e) {
			reject(e);
			return;
		}
		ws.binaryType = "arraybuffer";
		const reader = new NoiseFrameReader();
		let settled = false;
		const fail = (err) => {
			if (settled) return;
			settled = true;
			clearTimeout(timer);
			opts.signal?.removeEventListener("abort", onAbort);
			ws.onopen = ws.onmessage = ws.onclose = ws.onerror = null;
			try {
				ws.close();
			} catch {}
			reject(err);
		};
		const onAbort = () => fail(opts.signal.reason ?? new NoiseError("noise: aborted"));
		opts.signal?.addEventListener("abort", onAbort, { once: true });
		const timer = setTimeout(() => fail(new NoiseError("noise: handshake timed out")), opts.timeout ?? 3e4);
		ws.onerror = () => fail(new NoiseError(`noise: WebSocket to ${opts.url} failed`));
		ws.onclose = (ev) => fail(new NoiseError(`noise: WebSocket closed during handshake (${ev.code}${ev.reason ? " " + ev.reason : ""})`));
		ws.onmessage = (ev) => {
			const bytes = toBytes(ev.data);
			if (!bytes || settled) return;
			reader.push(bytes);
			let msg;
			try {
				msg = reader.next();
				if (!msg) return;
				if (msg[0] === 2 || msg[0] === 3) {
					const keys = hs.finish(msg);
					settled = true;
					clearTimeout(timer);
					opts.signal?.removeEventListener("abort", onAbort);
					const conn = new NoiseConn(ws, keys, reader, opts.protocolVersion);
					resolve(conn);
					queueMicrotask(() => conn.drain());
					return;
				}
				throw new NoiseError(`noise: unexpected handshake message type ${msg[0]}`);
			} catch (e) {
				fail(e);
			}
		};
	});
}
function toBytes(data) {
	if (data instanceof ArrayBuffer) return new Uint8Array(data);
	if (ArrayBuffer.isView(data)) return new Uint8Array(data.buffer, data.byteOffset, data.byteLength);
	return null;
}
function base64(b) {
	let s = "";
	for (let i = 0; i < b.length; i++) s += String.fromCharCode(b[i]);
	return btoa(s);
}
const ZERO_TIME = "0001-01-01T00:00:00Z";
function normalizeNode(n) {
	const out = { ...n };
	if (typeof n.DERP === "string" && n.DERP) {
		if (!out.HomeDERP) {
			const m = /^127\.3\.3\.40:(\d+)$/.exec(n.DERP);
			if (m) out.HomeDERP = Number(m[1]);
		}
		delete out.DERP;
	}
	out.HomeDERP ??= 0;
	out.Addresses = n.Addresses ?? [];
	out.Endpoints = n.Endpoints ?? [];
	if (n.AllowedIPs == null) out.AllowedIPs = [...out.Addresses];
	if (n.UnsignedPeerAPIOnly) out.AllowedIPs = [...out.Addresses];
	return out;
}
function parseTime(s) {
	if (!s || s === ZERO_TIME || s.startsWith("0001-01-01")) return null;
	const d = new Date(s);
	return Number.isNaN(d.getTime()) ? null : d;
}
var MapSession = class {
	peers = /* @__PURE__ */ new Map();
	self = null;
	derpMap = null;
	dns = null;
	domain = "";
	health = [];
	sshPolicy = null;
	controlTime = null;
	userProfiles = /* @__PURE__ */ new Map();
	packetFilters = /* @__PURE__ */ new Map();
	sessionHandle = "";
	seq = 0;
	updates = 0;
	now = () => /* @__PURE__ */ new Date();
	apply(resp) {
		if (resp.ControlTime) this.controlTime = parseTime(resp.ControlTime);
		if (resp.KeepAlive) return false;
		if (resp.MapSessionHandle) this.sessionHandle = resp.MapSessionHandle;
		if (resp.Seq) this.seq = resp.Seq;
		this.updates++;
		this.#applyPeers(resp);
		if (resp.Node) this.self = normalizeNode(resp.Node);
		for (const up of resp.UserProfiles ?? []) this.userProfiles.set(up.ID, up);
		if (resp.DERPMap) {
			const dm = { ...resp.DERPMap };
			if (dm.Regions) {
				const regions = {};
				for (const [id, r] of Object.entries(dm.Regions)) if (r) regions[id] = r;
				dm.Regions = regions;
			}
			const last = this.derpMap;
			if (last) {
				if (!dm.Regions) {
					dm.Regions = last.Regions;
					if (last.omitDefaultRegions !== void 0) dm.omitDefaultRegions = last.omitDefaultRegions;
				}
				if (!dm.HomeParams) {
					if (last.HomeParams) dm.HomeParams = last.HomeParams;
				} else if (!dm.HomeParams.RegionScore && last.HomeParams?.RegionScore) dm.HomeParams = {
					...dm.HomeParams,
					RegionScore: last.HomeParams.RegionScore
				};
			}
			dm.Regions ??= {};
			this.derpMap = dm;
		}
		if (resp.PacketFilter != null) this.packetFilters.set("base", resp.PacketFilter);
		if (resp.PacketFilters) {
			if ("*" in resp.PacketFilters && resp.PacketFilters["*"] == null) this.packetFilters.clear();
			for (const [k, v] of Object.entries(resp.PacketFilters)) {
				if (k === "*") continue;
				if (v) this.packetFilters.set(k, v);
				else this.packetFilters.delete(k);
			}
		}
		if (resp.DNSConfig) this.dns = resp.DNSConfig;
		if (resp.Domain) this.domain = resp.Domain;
		if (resp.Health != null) this.health = resp.Health;
		if (resp.SSHPolicy != null) this.sshPolicy = resp.SSHPolicy;
		return true;
	}
	#applyPeers(resp) {
		const peers = this.peers;
		if (resp.Peers && resp.Peers.length) {
			peers.clear();
			for (const n of resp.Peers) peers.set(n.ID, normalizeNode(n));
			return;
		}
		for (const id of resp.PeersRemoved ?? []) peers.delete(id);
		for (const n of resp.PeersChanged ?? []) peers.set(n.ID, normalizeNode(n));
		for (const [id, seen] of Object.entries(resp.PeerSeenChange ?? {})) {
			const p = peers.get(Number(id));
			if (!p) continue;
			peers.set(p.ID, {
				...p,
				LastSeen: seen ? this.now().toISOString() : null
			});
		}
		for (const [id, online] of Object.entries(resp.OnlineChange ?? {})) {
			const p = peers.get(Number(id));
			if (p) peers.set(p.ID, {
				...p,
				Online: online
			});
		}
		for (const pc of resp.PeersChangedPatch ?? []) {
			const p = peers.get(pc.NodeID);
			if (p) peers.set(p.ID, applyPeerChange(p, pc));
		}
	}
	netmap() {
		const self = this.self;
		if (!self) return null;
		const keyExpiry = parseTime(self.KeyExpiry);
		const now = this.controlTime ?? this.now();
		const filterKeys = [...this.packetFilters.keys()].sort();
		const userProfiles = {};
		for (const [id, up] of this.userProfiles) userProfiles[id] = up;
		return {
			self,
			nodeKey: self.Key,
			addresses: self.Addresses,
			keyExpiry,
			expired: Boolean(self.Expired) || keyExpiry !== null && keyExpiry.getTime() <= now.getTime(),
			name: (self.Name ?? "").replace(/\.$/, ""),
			peers: [...this.peers.values()].sort((a, b) => a.ID - b.ID),
			derpMap: this.derpMap,
			dns: this.dns,
			packetFilter: filterKeys.flatMap((k) => this.packetFilters.get(k)),
			domain: this.domain,
			userProfiles,
			health: this.health,
			sshPolicy: this.sshPolicy,
			controlTime: this.controlTime
		};
	}
};
function applyPeerChange(p, pc) {
	const n = { ...p };
	if (pc.DERPRegion) n.HomeDERP = pc.DERPRegion;
	if (pc.Cap) n.Cap = pc.Cap;
	if (pc.Endpoints) n.Endpoints = pc.Endpoints;
	if (pc.Key) n.Key = pc.Key;
	if (pc.DiscoKey) n.DiscoKey = pc.DiscoKey;
	if (pc.Online != null) n.Online = pc.Online;
	if (pc.LastSeen) n.LastSeen = pc.LastSeen;
	if (pc.KeyExpiry) n.KeyExpiry = pc.KeyExpiry;
	if (pc.KeySignature) n.KeySignature = pc.KeySignature;
	if (pc.CapMap) n.CapMap = pc.CapMap;
	return n;
}
function keyToText(prefix, raw) {
	if (raw.length !== 32) throw new Error(`key: ${prefix} key must be 32 bytes`);
	let s = prefix + ":";
	for (let i = 0; i < 32; i++) s += raw[i].toString(16).padStart(2, "0");
	return s;
}
function keyFromText(text, prefix) {
	const colon = text.indexOf(":");
	const got = colon < 0 ? "" : text.slice(0, colon);
	if (colon < 0 || prefix && got !== prefix) throw new Error(`key: expected ${prefix ?? "<prefix>"}:<hex>, got ${JSON.stringify(text.slice(0, 16))}`);
	const hex = text.slice(colon + 1);
	if (!/^[0-9a-fA-F]{64}$/.test(hex)) throw new Error(`key: bad hex in ${got} key`);
	const out = /* @__PURE__ */ new Uint8Array(32);
	for (let i = 0; i < 32; i++) out[i] = parseInt(hex.slice(2 * i, 2 * i + 2), 16);
	return out;
}
const ZERO_NODE_KEY = "nodekey:" + "0".repeat(64);
var HpackError = class extends Error {
	name = "HpackError";
};
const STATIC = [
	[":authority", ""],
	[":method", "GET"],
	[":method", "POST"],
	[":path", "/"],
	[":path", "/index.html"],
	[":scheme", "http"],
	[":scheme", "https"],
	[":status", "200"],
	[":status", "204"],
	[":status", "206"],
	[":status", "304"],
	[":status", "400"],
	[":status", "404"],
	[":status", "500"],
	["accept-charset", ""],
	["accept-encoding", "gzip, deflate"],
	["accept-language", ""],
	["accept-ranges", ""],
	["accept", ""],
	["access-control-allow-origin", ""],
	["age", ""],
	["allow", ""],
	["authorization", ""],
	["cache-control", ""],
	["content-disposition", ""],
	["content-encoding", ""],
	["content-language", ""],
	["content-length", ""],
	["content-location", ""],
	["content-range", ""],
	["content-type", ""],
	["cookie", ""],
	["date", ""],
	["etag", ""],
	["expect", ""],
	["expires", ""],
	["from", ""],
	["host", ""],
	["if-match", ""],
	["if-modified-since", ""],
	["if-none-match", ""],
	["if-range", ""],
	["if-unmodified-since", ""],
	["last-modified", ""],
	["link", ""],
	["location", ""],
	["max-forwards", ""],
	["proxy-authenticate", ""],
	["proxy-authorization", ""],
	["range", ""],
	["referer", ""],
	["refresh", ""],
	["retry-after", ""],
	["server", ""],
	["set-cookie", ""],
	["strict-transport-security", ""],
	["transfer-encoding", ""],
	["user-agent", ""],
	["vary", ""],
	["via", ""],
	["www-authenticate", ""]
];
const HUFF_CODES = new Uint32Array([
	8184,
	8388568,
	268435426,
	268435427,
	268435428,
	268435429,
	268435430,
	268435431,
	268435432,
	16777194,
	1073741820,
	268435433,
	268435434,
	1073741821,
	268435435,
	268435436,
	268435437,
	268435438,
	268435439,
	268435440,
	268435441,
	268435442,
	1073741822,
	268435443,
	268435444,
	268435445,
	268435446,
	268435447,
	268435448,
	268435449,
	268435450,
	268435451,
	20,
	1016,
	1017,
	4090,
	8185,
	21,
	248,
	2042,
	1018,
	1019,
	249,
	2043,
	250,
	22,
	23,
	24,
	0,
	1,
	2,
	25,
	26,
	27,
	28,
	29,
	30,
	31,
	92,
	251,
	32764,
	32,
	4091,
	1020,
	8186,
	33,
	93,
	94,
	95,
	96,
	97,
	98,
	99,
	100,
	101,
	102,
	103,
	104,
	105,
	106,
	107,
	108,
	109,
	110,
	111,
	112,
	113,
	114,
	252,
	115,
	253,
	8187,
	524272,
	8188,
	16380,
	34,
	32765,
	3,
	35,
	4,
	36,
	5,
	37,
	38,
	39,
	6,
	116,
	117,
	40,
	41,
	42,
	7,
	43,
	118,
	44,
	8,
	9,
	45,
	119,
	120,
	121,
	122,
	123,
	32766,
	2044,
	16381,
	8189,
	268435452,
	1048550,
	4194258,
	1048551,
	1048552,
	4194259,
	4194260,
	4194261,
	8388569,
	4194262,
	8388570,
	8388571,
	8388572,
	8388573,
	8388574,
	16777195,
	8388575,
	16777196,
	16777197,
	4194263,
	8388576,
	16777198,
	8388577,
	8388578,
	8388579,
	8388580,
	2097116,
	4194264,
	8388581,
	4194265,
	8388582,
	8388583,
	16777199,
	4194266,
	2097117,
	1048553,
	4194267,
	4194268,
	8388584,
	8388585,
	2097118,
	8388586,
	4194269,
	4194270,
	16777200,
	2097119,
	4194271,
	8388587,
	8388588,
	2097120,
	2097121,
	4194272,
	2097122,
	8388589,
	4194273,
	8388590,
	8388591,
	1048554,
	4194274,
	4194275,
	4194276,
	8388592,
	4194277,
	4194278,
	8388593,
	67108832,
	67108833,
	1048555,
	524273,
	4194279,
	8388594,
	4194280,
	33554412,
	67108834,
	67108835,
	67108836,
	134217694,
	134217695,
	67108837,
	16777201,
	33554413,
	524274,
	2097123,
	67108838,
	134217696,
	134217697,
	67108839,
	134217698,
	16777202,
	2097124,
	2097125,
	67108840,
	67108841,
	268435453,
	134217699,
	134217700,
	134217701,
	1048556,
	16777203,
	1048557,
	2097126,
	4194281,
	2097127,
	2097128,
	8388595,
	4194282,
	4194283,
	33554414,
	33554415,
	16777204,
	16777205,
	67108842,
	8388596,
	67108843,
	134217702,
	67108844,
	67108845,
	134217703,
	134217704,
	134217705,
	134217706,
	134217707,
	268435454,
	134217708,
	134217709,
	134217710,
	134217711,
	134217712,
	67108846,
	1073741823
]);
const HUFF_LENS = new Uint8Array([
	13,
	23,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	24,
	30,
	28,
	28,
	30,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	30,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	6,
	10,
	10,
	12,
	13,
	6,
	8,
	11,
	10,
	10,
	8,
	11,
	8,
	6,
	6,
	6,
	5,
	5,
	5,
	6,
	6,
	6,
	6,
	6,
	6,
	6,
	7,
	8,
	15,
	6,
	12,
	10,
	13,
	6,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	8,
	7,
	8,
	13,
	19,
	13,
	14,
	6,
	15,
	5,
	6,
	5,
	6,
	5,
	6,
	6,
	6,
	5,
	7,
	7,
	6,
	6,
	6,
	5,
	6,
	7,
	6,
	5,
	5,
	6,
	7,
	7,
	7,
	7,
	7,
	15,
	11,
	14,
	13,
	28,
	20,
	22,
	20,
	20,
	22,
	22,
	22,
	23,
	22,
	23,
	23,
	23,
	23,
	23,
	24,
	23,
	24,
	24,
	22,
	23,
	24,
	23,
	23,
	23,
	23,
	21,
	22,
	23,
	22,
	23,
	23,
	24,
	22,
	21,
	20,
	22,
	22,
	23,
	23,
	21,
	23,
	22,
	22,
	24,
	21,
	22,
	23,
	23,
	21,
	21,
	22,
	21,
	23,
	22,
	23,
	23,
	20,
	22,
	22,
	22,
	23,
	22,
	22,
	23,
	26,
	26,
	20,
	19,
	22,
	23,
	22,
	25,
	26,
	26,
	26,
	27,
	27,
	26,
	24,
	25,
	19,
	21,
	26,
	27,
	27,
	26,
	27,
	24,
	21,
	21,
	26,
	26,
	28,
	27,
	27,
	27,
	20,
	24,
	20,
	21,
	22,
	21,
	21,
	23,
	22,
	22,
	25,
	25,
	24,
	24,
	26,
	23,
	26,
	27,
	26,
	26,
	27,
	27,
	27,
	27,
	27,
	28,
	27,
	27,
	27,
	27,
	27,
	26,
	30
]);
function entrySize(name, value) {
	return utf8Length(name) + utf8Length(value) + 32;
}
const enc$1 = new TextEncoder();
const dec = new TextDecoder();
function utf8Length(s) {
	let n = 0;
	for (let i = 0; i < s.length; i++) {
		const c = s.charCodeAt(i);
		if (c < 128) n += 1;
		else if (c < 2048) n += 2;
		else if (c >= 55296 && c < 56320) {
			n += 4;
			i++;
		} else n += 3;
	}
	return n;
}
var DynamicTable = class {
	entries = [];
	size = 0;
	maxSize;
	constructor(maxSize) {
		this.maxSize = maxSize;
	}
	add(name, value) {
		const s = entrySize(name, value);
		this.entries.unshift([name, value]);
		this.size += s;
		this.evict();
	}
	resize(maxSize) {
		this.maxSize = maxSize;
		this.evict();
	}
	evict() {
		while (this.size > this.maxSize && this.entries.length) {
			const [n, v] = this.entries.pop();
			this.size -= entrySize(n, v);
		}
	}
};
const TRIE = (() => {
	const t = [0, 0];
	let nodes = 1;
	for (let sym = 0; sym < 257; sym++) {
		const code = HUFF_CODES[sym];
		const len = HUFF_LENS[sym];
		let node = 0;
		for (let b = len - 1; b >= 0; b--) {
			const bit = code >>> b & 1;
			const slot = 2 * node + bit;
			if (b === 0) t[slot] = -1 - sym;
			else {
				if (!t[slot]) {
					t[slot] = nodes++;
					t.push(0, 0);
				}
				node = t[slot];
			}
		}
	}
	return Int32Array.from(t);
})();
function huffmanDecode(data) {
	const out = [];
	let node = 0;
	let depth = 0;
	let allOnes = true;
	for (let i = 0; i < data.length; i++) {
		const byte = data[i];
		for (let b = 7; b >= 0; b--) {
			const bit = byte >> b & 1;
			const next = TRIE[2 * node + bit];
			depth++;
			if (!bit) allOnes = false;
			if (next < 0) {
				const sym = -1 - next;
				if (sym === 256) throw new HpackError("hpack: EOS in Huffman string");
				out.push(sym);
				node = 0;
				depth = 0;
				allOnes = true;
			} else if (next === 0) throw new HpackError("hpack: invalid Huffman code");
			else node = next;
		}
	}
	if (depth > 7 || !allOnes) throw new HpackError("hpack: invalid Huffman padding");
	return Uint8Array.from(out);
}
function huffmanLength(data) {
	let bits = 0;
	for (let i = 0; i < data.length; i++) bits += HUFF_LENS[data[i]];
	return bits + 7 >> 3;
}
function huffmanEncode(data) {
	const out = new Uint8Array(huffmanLength(data));
	let acc = 0;
	let nbits = 0;
	let o = 0;
	for (let i = 0; i < data.length; i++) {
		const sym = data[i];
		acc = acc * 2 ** HUFF_LENS[sym] + HUFF_CODES[sym];
		nbits += HUFF_LENS[sym];
		while (nbits >= 8) {
			nbits -= 8;
			out[o++] = Math.floor(acc / 2 ** nbits) & 255;
			acc %= 2 ** nbits;
		}
	}
	if (nbits > 0) out[o++] = (acc << 8 - nbits | 255 >> nbits) & 255;
	return out;
}
const MAX_HEADER_LIST_SIZE = 262144;
var HpackDecoder = class {
	#table;
	maxAllowedSize;
	constructor(maxTableSize = 4096) {
		this.#table = new DynamicTable(maxTableSize);
		this.maxAllowedSize = maxTableSize;
	}
	get dynamicTable() {
		return this.#table.entries;
	}
	get dynamicTableSize() {
		return this.#table.size;
	}
	#entry(index) {
		if (index <= 0) throw new HpackError("hpack: index 0");
		if (index <= STATIC.length) {
			const e = STATIC[index - 1];
			return [e[0], e[1]];
		}
		const e = this.#table.entries[index - STATIC.length - 1];
		if (!e) throw new HpackError(`hpack: index ${index} out of range`);
		return [e[0], e[1]];
	}
	decode(block, maxListSize = MAX_HEADER_LIST_SIZE) {
		const out = [];
		let listSize = 0;
		const push = (f) => {
			listSize += f[0].length + f[1].length + 32;
			if (listSize > maxListSize) throw new HpackError(`hpack: header list over ${maxListSize} octets`);
			out.push(f);
		};
		let p = 0;
		let fieldSeen = false;
		const int = (prefix) => {
			const r = decodeInt(block, p, prefix);
			p = r.next;
			return r.value;
		};
		const str = () => {
			if (p >= block.length) throw new HpackError("hpack: truncated string");
			const huff = (block[p] & 128) !== 0;
			const len = int(7);
			if (p + len > block.length) throw new HpackError("hpack: truncated string");
			const raw = block.subarray(p, p + len);
			p += len;
			return dec.decode(huff ? huffmanDecode(raw) : raw);
		};
		while (p < block.length) {
			const b = block[p];
			if (b & 128) {
				push(this.#entry(int(7)));
				fieldSeen = true;
			} else if (b & 64) {
				const idx = int(6);
				const name = idx ? this.#entry(idx)[0] : str();
				const value = str();
				this.#table.add(name, value);
				push([name, value]);
				fieldSeen = true;
			} else if (b & 32) {
				if (fieldSeen) throw new HpackError("hpack: table size update after a field");
				const size = int(5);
				if (size > this.maxAllowedSize) throw new HpackError(`hpack: table size ${size} over the limit`);
				this.#table.resize(size);
			} else {
				const idx = int(4);
				push([idx ? this.#entry(idx)[0] : str(), str()]);
				fieldSeen = true;
			}
		}
		return out;
	}
};
function decodeInt(buf, p, prefix) {
	if (p >= buf.length) throw new HpackError("hpack: truncated integer");
	const max = (1 << prefix) - 1;
	let value = buf[p++] & max;
	if (value < max) return {
		value,
		next: p
	};
	let m = 0;
	for (;;) {
		if (p >= buf.length) throw new HpackError("hpack: truncated integer");
		const b = buf[p++];
		value += (b & 127) * 2 ** m;
		m += 7;
		if (!(b & 128)) break;
		if (m > 28) throw new HpackError("hpack: integer overflow");
	}
	return {
		value,
		next: p
	};
}
var HpackEncoder = class {
	#table;
	#pendingSizeUpdate = null;
	indexing;
	constructor(maxTableSize = 4096, indexing = true) {
		this.#table = new DynamicTable(maxTableSize);
		this.indexing = indexing;
	}
	get dynamicTable() {
		return this.#table.entries;
	}
	setMaxTableSize(size) {
		const s = Math.min(size, 4096);
		if (s === this.#table.maxSize && this.#pendingSizeUpdate === null) return;
		this.#table.resize(s);
		this.#pendingSizeUpdate = s;
	}
	encode(headers, opts = {}) {
		const out = [];
		const huffman = opts.huffman ?? "auto";
		if (this.#pendingSizeUpdate !== null) {
			encodeInt(out, this.#pendingSizeUpdate, 5, 32);
			this.#pendingSizeUpdate = null;
		}
		for (const [name, value] of headers) {
			const sensitive = name === "authorization";
			let nameIdx = 0;
			let fullIdx = 0;
			for (let i = 0; i < STATIC.length && !fullIdx; i++) {
				const e = STATIC[i];
				if (e[0] !== name) continue;
				if (!nameIdx) nameIdx = i + 1;
				if (e[1] === value) fullIdx = i + 1;
			}
			const dyn = this.#table.entries;
			for (let i = 0; i < dyn.length && !fullIdx; i++) {
				const e = dyn[i];
				if (e[0] !== name) continue;
				if (!nameIdx) nameIdx = STATIC.length + i + 1;
				if (e[1] === value) fullIdx = STATIC.length + i + 1;
			}
			if (fullIdx && !sensitive) {
				encodeInt(out, fullIdx, 7, 128);
				continue;
			}
			if (sensitive) encodeInt(out, nameIdx, 4, 16);
			else if (this.indexing) encodeInt(out, nameIdx, 6, 64);
			else encodeInt(out, nameIdx, 4, 0);
			if (!nameIdx) encodeString(out, name, huffman);
			encodeString(out, value, huffman);
			if (this.indexing && !sensitive) this.#table.add(name, value);
		}
		return Uint8Array.from(out);
	}
};
function encodeInt(out, value, prefix, flags) {
	const max = (1 << prefix) - 1;
	if (value < max) {
		out.push(flags | value);
		return;
	}
	out.push(flags | max);
	value -= max;
	while (value >= 128) {
		out.push(value % 128 | 128);
		value = Math.floor(value / 128);
	}
	out.push(value);
}
function encodeString(out, s, huffman) {
	const raw = enc$1.encode(s);
	const useHuff = huffman === true || huffman === "auto" && huffmanLength(raw) < raw.length;
	const data = useHuff ? huffmanEncode(raw) : raw;
	encodeInt(out, data.length, 7, useHuff ? 128 : 0);
	for (let i = 0; i < data.length; i++) out.push(data[i]);
}
const H2_ERRORS = {
	NO_ERROR: 0,
	PROTOCOL_ERROR: 1,
	INTERNAL_ERROR: 2,
	FLOW_CONTROL_ERROR: 3,
	SETTINGS_TIMEOUT: 4,
	STREAM_CLOSED: 5,
	FRAME_SIZE_ERROR: 6,
	REFUSED_STREAM: 7,
	CANCEL: 8,
	COMPRESSION_ERROR: 9,
	CONNECT_ERROR: 10,
	ENHANCE_YOUR_CALM: 11,
	INADEQUATE_SECURITY: 12,
	HTTP_1_1_REQUIRED: 13
};
var H2Error = class extends Error {
	name = "H2Error";
	code;
	retryable;
	constructor(message, code = H2_ERRORS.INTERNAL_ERROR, retryable = false) {
		super(message);
		this.code = code;
		this.retryable = retryable;
	}
};
const PREFACE = new TextEncoder().encode("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n");
const textDecoder$1 = new TextDecoder();
const textEncoder$1 = new TextEncoder();
const DATA = 0;
const HEADERS = 1;
const PRIORITY = 2;
const RST_STREAM = 3;
const SETTINGS = 4;
const PUSH_PROMISE = 5;
const PING = 6;
const GOAWAY = 7;
const WINDOW_UPDATE = 8;
const CONTINUATION = 9;
const END_STREAM = 1;
const ACK = 1;
const END_HEADERS = 4;
const PADDED = 8;
const PRIORITY_FLAG = 32;
const S_HEADER_TABLE_SIZE = 1;
const S_ENABLE_PUSH = 2;
const S_MAX_CONCURRENT_STREAMS = 3;
const S_INITIAL_WINDOW_SIZE = 4;
const S_MAX_FRAME_SIZE = 5;
const DEFAULT_WINDOW = 65535;
const MAX_WINDOW = 2147483647;
const OUR_MAX_FRAME = 16384;
const MAX_HEADER_BLOCK = 65536;
var H2Connection = class {
	#t;
	#log;
	#enc = new HpackEncoder();
	#dec = new HpackDecoder();
	#streams = /* @__PURE__ */ new Map();
	#streamWindow;
	#connWindowTarget;
	#buf = /* @__PURE__ */ new Uint8Array(0);
	#nextId = 1;
	#peerInitialWindow = DEFAULT_WINDOW;
	#peerMaxFrame = 16384;
	#peerMaxStreams = 1e400;
	#connSendWindow = DEFAULT_WINDOW;
	#connRecvWindow;
	#connRecvUnacked = 0;
	#hdrStream = 0;
	#hdrEndStream = false;
	#hdrChunks = [];
	#hdrBytes = 0;
	#goaway = false;
	#closed = false;
	#closeError = null;
	#waiting = [];
	#pings = /* @__PURE__ */ new Map();
	#readyResolve;
	ready;
	onclose = null;
	constructor(transport, opts = {}) {
		this.#t = transport;
		this.#log = opts.logger ?? (() => {});
		this.#streamWindow = Math.min(opts.streamWindow ?? 4 << 20, MAX_WINDOW);
		this.#connWindowTarget = Math.min(opts.connectionWindow ?? 16 << 20, MAX_WINDOW);
		this.#connRecvWindow = this.#connWindowTarget;
		this.ready = new Promise((r) => this.#readyResolve = r);
		const settings = this.#frame(SETTINGS, 0, 0, settingsPayload([
			[S_ENABLE_PUSH, 0],
			[S_INITIAL_WINDOW_SIZE, this.#streamWindow],
			[S_MAX_FRAME_SIZE, OUR_MAX_FRAME]
		]));
		const parts = [PREFACE, settings];
		if (this.#connWindowTarget > DEFAULT_WINDOW) parts.push(this.#windowUpdateFrame(0, this.#connWindowTarget - DEFAULT_WINDOW));
		this.#t.write(concat(parts));
	}
	get closed() {
		return this.#closed || this.#goaway;
	}
	get activeStreams() {
		return this.#streams.size;
	}
	request(init) {
		if (this.#closed || this.#goaway) return Promise.reject(this.#closeError ?? new H2Error("h2: connection closed", H2_ERRORS.NO_ERROR, true));
		if (init.signal?.aborted) return Promise.reject(init.signal.reason);
		const body = typeof init.body === "string" ? textEncoder$1.encode(init.body) : init.body ?? /* @__PURE__ */ new Uint8Array(0);
		const headers = [
			[":method", init.method ?? (init.body !== void 0 ? "POST" : "GET")],
			[":scheme", init.scheme ?? "https"],
			[":authority", init.authority],
			[":path", init.path]
		];
		const extra = init.headers ?? {};
		const list = Array.isArray(extra) ? extra : Object.entries(extra);
		for (const [n, v] of list) {
			const name = n.toLowerCase();
			if (name === "connection" || name === "host" || name === "transfer-encoding" || name === "keep-alive") continue;
			headers.push([name, v]);
		}
		if (body.length && !headers.some(([n]) => n === "content-length")) headers.push(["content-length", String(body.length)]);
		return new Promise((resolve, reject) => {
			const s = {
				id: 0,
				sendWindow: 0,
				recvWindow: this.#streamWindow,
				recvUnacked: 0,
				body,
				bodyOffset: 0,
				endSent: false,
				headersSent: false,
				pendingHeaders: headers,
				responded: false,
				remoteEnded: false,
				done: false,
				queue: [],
				wake: null,
				error: null,
				resolve,
				reject,
				onAbort: null,
				signal: init.signal
			};
			if (init.signal) {
				s.onAbort = () => this.#cancel(s, init.signal.reason ?? new H2Error("h2: aborted", H2_ERRORS.CANCEL));
				init.signal.addEventListener("abort", s.onAbort, { once: true });
			}
			this.#open(s);
		});
	}
	ping() {
		if (this.#closed) return Promise.reject(this.#closeError ?? new H2Error("h2: connection closed", H2_ERRORS.NO_ERROR));
		const data = /* @__PURE__ */ new Uint8Array(8);
		crypto.getRandomValues(data);
		const key = hex$4(data);
		const t0 = Date.now();
		return new Promise((resolve, reject) => {
			this.#pings.set(key, {
				resolve: () => resolve(Date.now() - t0),
				reject
			});
			this.#send(PING, 0, 0, data);
		});
	}
	close() {
		if (this.#closed) return;
		this.#sendGoaway(H2_ERRORS.NO_ERROR, "");
		this.#shutdown(new H2Error("h2: connection closed", H2_ERRORS.NO_ERROR, false), false);
	}
	transportClosed(err) {
		if (this.#closed) return;
		this.#shutdown(err ?? new H2Error("h2: connection lost", H2_ERRORS.CONNECT_ERROR));
	}
	receive(chunk) {
		if (this.#closed) return;
		this.#buf = this.#buf.length ? concat([this.#buf, chunk]) : chunk;
		let p = 0;
		try {
			while (this.#buf.length - p >= 9) {
				const b = this.#buf;
				const len = b[p] << 16 | b[p + 1] << 8 | b[p + 2];
				if (len > OUR_MAX_FRAME) throw new H2Error(`h2: frame of ${len} bytes`, H2_ERRORS.FRAME_SIZE_ERROR);
				if (b.length - p < 9 + len) break;
				const type = b[p + 3];
				const flags = b[p + 4];
				const id = ((b[p + 5] & 127) << 24 | b[p + 6] << 16 | b[p + 7] << 8 | b[p + 8]) >>> 0;
				const payload = b.subarray(p + 9, p + 9 + len);
				p += 9 + len;
				this.#onFrame(type, flags, id, payload);
				if (this.#closed) return;
			}
		} catch (e) {
			const err = e instanceof H2Error ? e : e instanceof HpackError ? new H2Error(e.message, H2_ERRORS.COMPRESSION_ERROR) : new H2Error(String(e?.message ?? e), H2_ERRORS.INTERNAL_ERROR);
			this.#log(`h2: connection error: ${err.message}`);
			this.#sendGoaway(err.code, err.message);
			this.#shutdown(err);
			return;
		}
		this.#buf = p === this.#buf.length ? /* @__PURE__ */ new Uint8Array(0) : this.#buf.slice(p);
	}
	#onFrame(type, flags, id, payload) {
		if (this.#hdrStream && type !== CONTINUATION) throw new H2Error("h2: expected CONTINUATION", H2_ERRORS.PROTOCOL_ERROR);
		switch (type) {
			case DATA: return this.#onData(flags, id, payload);
			case HEADERS: return this.#onHeaders(flags, id, payload);
			case PRIORITY: return;
			case RST_STREAM: {
				if (!id || payload.length !== 4) throw new H2Error("h2: bad RST_STREAM", H2_ERRORS.PROTOCOL_ERROR);
				const code = u32$3(payload, 0);
				const s = this.#streams.get(id);
				if (s) this.#fail(s, new H2Error(`h2: stream ${id} reset by server (code ${code})`, code, code === H2_ERRORS.REFUSED_STREAM && !s.responded), false);
				return;
			}
			case SETTINGS: return this.#onSettings(flags, id, payload);
			case PUSH_PROMISE: throw new H2Error("h2: PUSH_PROMISE with push disabled", H2_ERRORS.PROTOCOL_ERROR);
			case PING:
				if (id || payload.length !== 8) throw new H2Error("h2: bad PING", H2_ERRORS.PROTOCOL_ERROR);
				if (flags & ACK) {
					const cb = this.#pings.get(hex$4(payload));
					if (cb) {
						this.#pings.delete(hex$4(payload));
						cb.resolve();
					}
				} else this.#send(PING, ACK, 0, payload.slice());
				return;
			case GOAWAY: {
				if (id || payload.length < 8) throw new H2Error("h2: bad GOAWAY", H2_ERRORS.PROTOCOL_ERROR);
				const last = u32$3(payload, 0) & 2147483647;
				const code = u32$3(payload, 4);
				const debug = textDecoder$1.decode(payload.subarray(8));
				this.#log(`h2: GOAWAY last=${last} code=${code}${debug ? " " + debug : ""}`);
				this.#goaway = true;
				for (const s of [...this.#streams.values()]) if (s.id > last || !s.headersSent) this.#fail(s, new H2Error(`h2: server going away (code ${code})`, code, true), false);
				if (code !== H2_ERRORS.NO_ERROR) this.#closeError = new H2Error(`h2: GOAWAY code ${code}${debug ? ": " + debug : ""}`, code, true);
				this.#runWaiting();
				this.#maybeFinish();
				return;
			}
			case WINDOW_UPDATE: {
				if (payload.length !== 4) throw new H2Error("h2: bad WINDOW_UPDATE", H2_ERRORS.FRAME_SIZE_ERROR);
				const inc = u32$3(payload, 0) & 2147483647;
				if (!id) {
					if (!inc) throw new H2Error("h2: zero WINDOW_UPDATE", H2_ERRORS.PROTOCOL_ERROR);
					this.#connSendWindow += inc;
					if (this.#connSendWindow > MAX_WINDOW) throw new H2Error("h2: connection window overflow", H2_ERRORS.FLOW_CONTROL_ERROR);
				} else {
					const s = this.#streams.get(id);
					if (!s) return;
					if (!inc) {
						this.#resetStream(s, H2_ERRORS.PROTOCOL_ERROR, new H2Error("h2: zero WINDOW_UPDATE", H2_ERRORS.PROTOCOL_ERROR));
						return;
					}
					s.sendWindow += inc;
					if (s.sendWindow > MAX_WINDOW) {
						this.#resetStream(s, H2_ERRORS.FLOW_CONTROL_ERROR, new H2Error("h2: stream window overflow", H2_ERRORS.FLOW_CONTROL_ERROR));
						return;
					}
				}
				this.#flush();
				return;
			}
			case CONTINUATION:
				if (!this.#hdrStream || id !== this.#hdrStream) throw new H2Error("h2: unexpected CONTINUATION", H2_ERRORS.PROTOCOL_ERROR);
				this.#hdrChunks.push(payload.slice());
				this.#hdrBytes += payload.length;
				if (this.#hdrBytes > 65536) throw new H2Error(`h2: header block over ${MAX_HEADER_BLOCK} bytes`, H2_ERRORS.ENHANCE_YOUR_CALM);
				if (flags & END_HEADERS) this.#endHeaderBlock();
				return;
			default: return;
		}
	}
	#onSettings(flags, id, payload) {
		if (id) throw new H2Error("h2: SETTINGS on a stream", H2_ERRORS.PROTOCOL_ERROR);
		if (flags & ACK) {
			if (payload.length) throw new H2Error("h2: SETTINGS ACK with payload", H2_ERRORS.FRAME_SIZE_ERROR);
			return;
		}
		if (payload.length % 6) throw new H2Error("h2: bad SETTINGS length", H2_ERRORS.FRAME_SIZE_ERROR);
		for (let i = 0; i < payload.length; i += 6) {
			const key = payload[i] << 8 | payload[i + 1];
			const value = u32$3(payload, i + 2);
			switch (key) {
				case S_HEADER_TABLE_SIZE:
					this.#enc.setMaxTableSize(value);
					break;
				case S_MAX_CONCURRENT_STREAMS:
					this.#peerMaxStreams = value;
					break;
				case S_INITIAL_WINDOW_SIZE: {
					if (value > MAX_WINDOW) throw new H2Error("h2: INITIAL_WINDOW_SIZE too large", H2_ERRORS.FLOW_CONTROL_ERROR);
					const delta = value - this.#peerInitialWindow;
					this.#peerInitialWindow = value;
					for (const s of this.#streams.values()) {
						if (!s.headersSent) continue;
						s.sendWindow += delta;
						if (s.sendWindow > MAX_WINDOW) throw new H2Error("h2: stream window overflow", H2_ERRORS.FLOW_CONTROL_ERROR);
					}
					break;
				}
				case S_MAX_FRAME_SIZE:
					if (value < 16384 || value > 16777215) throw new H2Error("h2: bad MAX_FRAME_SIZE", H2_ERRORS.PROTOCOL_ERROR);
					this.#peerMaxFrame = value;
			}
		}
		this.#send(SETTINGS, ACK, 0, /* @__PURE__ */ new Uint8Array(0));
		this.#readyResolve();
		this.#flush();
	}
	#onHeaders(flags, id, payload) {
		if (!id) throw new H2Error("h2: HEADERS on stream 0", H2_ERRORS.PROTOCOL_ERROR);
		let p = 0;
		let end = payload.length;
		if (flags & PADDED) {
			const pad = payload[0] ?? 0;
			p = 1;
			end -= pad;
		}
		if (flags & PRIORITY_FLAG) p += 5;
		if (p > end) throw new H2Error("h2: bad HEADERS padding", H2_ERRORS.PROTOCOL_ERROR);
		this.#hdrStream = id;
		this.#hdrEndStream = (flags & END_STREAM) !== 0;
		this.#hdrChunks = [payload.slice(p, end)];
		this.#hdrBytes = end - p;
		if (flags & END_HEADERS) this.#endHeaderBlock();
	}
	#endHeaderBlock() {
		const id = this.#hdrStream;
		const endStream = this.#hdrEndStream;
		const block = concat(this.#hdrChunks);
		this.#hdrStream = 0;
		this.#hdrChunks = [];
		const fields = this.#dec.decode(block);
		const s = this.#streams.get(id);
		if (!s) {
			if (id >= this.#nextId || !(id & 1)) throw new H2Error(`h2: HEADERS on idle stream ${id}`, H2_ERRORS.PROTOCOL_ERROR);
			return;
		}
		if (!s.responded) {
			const status = Number(fields.find(([n]) => n === ":status")?.[1]);
			if (!Number.isInteger(status)) {
				this.#resetStream(s, H2_ERRORS.PROTOCOL_ERROR, new H2Error("h2: response without :status", H2_ERRORS.PROTOCOL_ERROR));
				return;
			}
			if (status >= 100 && status < 200) return;
			s.responded = true;
			s.resolve(this.#response(s, status, fields.filter(([n]) => !n.startsWith(":"))));
		}
		if (endStream) this.#remoteEnd(s);
	}
	#onData(flags, id, payload) {
		if (!id) throw new H2Error("h2: DATA on stream 0", H2_ERRORS.PROTOCOL_ERROR);
		this.#connRecvWindow -= payload.length;
		if (this.#connRecvWindow < 0) throw new H2Error("h2: connection window exceeded", H2_ERRORS.FLOW_CONTROL_ERROR);
		this.#creditConnection(payload.length);
		let p = 0;
		let end = payload.length;
		if (flags & PADDED) {
			const pad = payload[0] ?? 0;
			p = 1;
			end -= pad;
			if (end < p) throw new H2Error("h2: bad DATA padding", H2_ERRORS.PROTOCOL_ERROR);
		}
		const s = this.#streams.get(id);
		if (!s) {
			if (id >= this.#nextId || !(id & 1)) throw new H2Error(`h2: DATA on idle stream ${id}`, H2_ERRORS.PROTOCOL_ERROR);
			return;
		}
		if (!s.responded || s.remoteEnded) {
			this.#resetStream(s, H2_ERRORS.PROTOCOL_ERROR, new H2Error("h2: DATA before headers or after end", H2_ERRORS.PROTOCOL_ERROR));
			return;
		}
		s.recvWindow -= payload.length;
		if (s.recvWindow < 0) {
			this.#resetStream(s, H2_ERRORS.FLOW_CONTROL_ERROR, new H2Error("h2: stream window exceeded", H2_ERRORS.FLOW_CONTROL_ERROR));
			return;
		}
		this.#creditStream(s, payload.length - (end - p));
		if (end > p) {
			s.queue.push(payload.slice(p, end));
			s.wake?.();
		}
		if (flags & END_STREAM) this.#remoteEnd(s);
	}
	#open(s) {
		if (s.done) return;
		if (this.#closed || this.#goaway) {
			this.#fail(s, this.#closeError ?? new H2Error("h2: connection closed", H2_ERRORS.NO_ERROR, true), false);
			return;
		}
		if (this.#activeOpened() >= this.#peerMaxStreams) {
			this.#waiting.push(() => this.#open(s));
			return;
		}
		if (this.#nextId > MAX_WINDOW) {
			this.#goaway = true;
			this.#fail(s, new H2Error("h2: stream ids exhausted", H2_ERRORS.NO_ERROR, true), false);
			return;
		}
		s.id = this.#nextId;
		this.#nextId += 2;
		s.sendWindow = this.#peerInitialWindow;
		this.#streams.set(s.id, s);
		const block = this.#enc.encode(s.pendingHeaders);
		s.pendingHeaders = null;
		s.headersSent = true;
		const endStream = s.body.length === 0;
		if (endStream) s.endSent = true;
		const max = this.#peerMaxFrame;
		const frames = [];
		for (let off = 0; off < block.length || off === 0; off += max) {
			const part = block.subarray(off, off + max);
			const last = off + max >= block.length;
			const type = off === 0 ? HEADERS : CONTINUATION;
			const fl = (last ? END_HEADERS : 0) | (off === 0 && endStream ? END_STREAM : 0);
			frames.push(this.#frame(type, fl, s.id, part));
			if (last) break;
		}
		this.#t.write(concat(frames));
		this.#flush();
	}
	#activeOpened() {
		let n = 0;
		for (const s of this.#streams.values()) if (s.headersSent) n++;
		return n;
	}
	#flush() {
		if (this.#closed) return;
		const frames = [];
		for (const s of this.#streams.values()) {
			if (!s.headersSent || s.endSent) continue;
			while (s.bodyOffset < s.body.length) {
				const n = Math.min(s.body.length - s.bodyOffset, this.#peerMaxFrame, this.#connSendWindow, s.sendWindow);
				if (n <= 0) break;
				const chunk = s.body.subarray(s.bodyOffset, s.bodyOffset + n);
				s.bodyOffset += n;
				s.sendWindow -= n;
				this.#connSendWindow -= n;
				const last = s.bodyOffset === s.body.length;
				frames.push(this.#frame(DATA, last ? END_STREAM : 0, s.id, chunk));
				if (last) s.endSent = true;
			}
		}
		if (frames.length) this.#t.write(concat(frames));
	}
	#response(s, status, headers) {
		const body = new ReadableStream({
			pull: (controller) => {
				if (s.queue.length || s.error || s.remoteEnded) return this.#pullAgain(s, controller);
				return new Promise((wake) => s.wake = () => {
					s.wake = null;
					wake();
				}).then(() => this.#pullAgain(s, controller));
			},
			cancel: (reason) => {
				if (!s.done) this.#cancel(s, reason instanceof Error ? reason : new H2Error("h2: body cancelled", H2_ERRORS.CANCEL));
			}
		}, { highWaterMark: 0 });
		const res = {
			status,
			headers,
			header: (name) => headers.find(([n]) => n === name.toLowerCase())?.[1],
			body,
			bytes: async () => {
				const parts = [];
				const reader = body.getReader();
				for (;;) {
					const { value, done } = await reader.read();
					if (done) break;
					parts.push(value);
				}
				return concat(parts);
			},
			text: async () => textDecoder$1.decode(await res.bytes()),
			json: async () => JSON.parse(await res.text())
		};
		return res;
	}
	#pullAgain(s, controller) {
		const chunk = s.queue.shift();
		if (chunk) {
			controller.enqueue(chunk);
			this.#creditStream(s, chunk.length);
		} else if (s.error) controller.error(s.error);
		else if (s.remoteEnded) {
			controller.close();
			this.#finish(s);
		}
	}
	#creditStream(s, n) {
		if (!n || s.remoteEnded || s.done) return;
		s.recvUnacked += n;
		if (s.recvUnacked >= this.#streamWindow / 2) {
			this.#send(WINDOW_UPDATE, 0, s.id, u32bytes(s.recvUnacked));
			s.recvWindow += s.recvUnacked;
			s.recvUnacked = 0;
		}
	}
	#creditConnection(n) {
		if (!n) return;
		this.#connRecvUnacked += n;
		if (this.#connRecvUnacked >= this.#connWindowTarget / 2) {
			this.#send(WINDOW_UPDATE, 0, 0, u32bytes(this.#connRecvUnacked));
			this.#connRecvWindow += this.#connRecvUnacked;
			this.#connRecvUnacked = 0;
		}
	}
	#remoteEnd(s) {
		s.remoteEnded = true;
		s.wake?.();
		if (!s.endSent) {
			this.#send(RST_STREAM, 0, s.id, u32bytes(H2_ERRORS.NO_ERROR));
			s.endSent = true;
		}
		if (!s.queue.length) this.#finish(s);
	}
	#finish(s) {
		if (s.done) return;
		if (s.queue.length && !s.error) return;
		s.done = true;
		this.#streams.delete(s.id);
		if (s.onAbort) s.signal?.removeEventListener("abort", s.onAbort);
		this.#runWaiting();
		this.#maybeFinish();
	}
	#fail(s, err, sendReset, code = H2_ERRORS.CANCEL) {
		if (s.done) return;
		if (sendReset && s.headersSent && !this.#closed) this.#send(RST_STREAM, 0, s.id, u32bytes(code));
		s.error = err;
		s.queue.length = 0;
		if (!s.responded) s.reject(err);
		s.wake?.();
		s.done = true;
		if (s.id) this.#streams.delete(s.id);
		if (s.onAbort) s.signal?.removeEventListener("abort", s.onAbort);
		this.#runWaiting();
		this.#maybeFinish();
	}
	#resetStream(s, code, err) {
		this.#fail(s, err, true, code);
	}
	#cancel(s, reason) {
		this.#fail(s, reason, true, H2_ERRORS.CANCEL);
	}
	#runWaiting() {
		const w = this.#waiting;
		this.#waiting = [];
		for (const f of w) f();
	}
	#maybeFinish() {
		if (this.#goaway && !this.#closed && this.#streams.size === 0) this.#shutdown(this.#closeError ?? new H2Error("h2: server closed the connection", H2_ERRORS.NO_ERROR, true), this.#closeError !== null);
	}
	#shutdown(err, reportError = true) {
		if (this.#closed) return;
		this.#closed = true;
		this.#closeError = err;
		for (const s of [...this.#streams.values()]) {
			const e = s.headersSent ? err : new H2Error(err.message, H2_ERRORS.NO_ERROR, true);
			this.#fail(s, e, false);
		}
		this.#runWaiting();
		for (const p of this.#pings.values()) p.reject(err);
		this.#pings.clear();
		try {
			this.#t.close();
		} catch {}
		this.#readyResolve();
		this.onclose?.(reportError ? err : void 0);
	}
	#sendGoaway(code, debug) {
		if (this.#closed) return;
		const msg = textEncoder$1.encode(debug.slice(0, 200));
		const p = new Uint8Array(8 + msg.length);
		p.set(u32bytes(0), 0);
		p.set(u32bytes(code), 4);
		p.set(msg, 8);
		try {
			this.#send(GOAWAY, 0, 0, p);
		} catch {}
	}
	#windowUpdateFrame(id, inc) {
		return this.#frame(WINDOW_UPDATE, 0, id, u32bytes(inc));
	}
	#send(type, flags, id, payload) {
		if (this.#closed) return;
		this.#t.write(this.#frame(type, flags, id, payload));
	}
	#frame(type, flags, id, payload) {
		const f = new Uint8Array(9 + payload.length);
		f[0] = payload.length >> 16 & 255;
		f[1] = payload.length >> 8 & 255;
		f[2] = payload.length & 255;
		f[3] = type;
		f[4] = flags;
		f[5] = id >>> 24 & 127;
		f[6] = id >>> 16 & 255;
		f[7] = id >>> 8 & 255;
		f[8] = id & 255;
		f.set(payload, 9);
		return f;
	}
};
function settingsPayload(list) {
	const p = new Uint8Array(list.length * 6);
	list.forEach(([k, v], i) => {
		p[i * 6] = k >> 8;
		p[i * 6 + 1] = k & 255;
		p.set(u32bytes(v), i * 6 + 2);
	});
	return p;
}
function u32$3(b, p) {
	return (b[p] << 24 | b[p + 1] << 16 | b[p + 2] << 8 | b[p + 3]) >>> 0;
}
function u32bytes(v) {
	return Uint8Array.of(v >>> 24 & 255, v >>> 16 & 255, v >>> 8 & 255, v & 255);
}
function hex$4(b) {
	let s = "";
	for (let i = 0; i < b.length; i++) s += b[i].toString(16).padStart(2, "0");
	return s;
}
function concat(parts) {
	if (parts.length === 1) return parts[0];
	let n = 0;
	for (const p of parts) n += p.length;
	const out = new Uint8Array(n);
	let o = 0;
	for (const p of parts) {
		out.set(p, o);
		o += p.length;
	}
	return out;
}
const EMPTY$1 = /* @__PURE__ */ new Uint8Array(0);
var ChunkQueue = class {
	#chunks = [];
	#head = 0;
	length = 0;
	push(chunk) {
		if (!chunk.length) return;
		this.#chunks.push(chunk);
		this.length += chunk.length;
	}
	peek(n) {
		const c = this.#chunks[0];
		if (!c || n === 0) return EMPTY$1;
		if (c.length - this.#head >= n) return c.subarray(this.#head, this.#head + n);
		return this.#copy(n, false);
	}
	take(n) {
		const c = this.#chunks[0];
		if (!c || n === 0) return EMPTY$1;
		if (c.length - this.#head >= n) {
			const out = c.subarray(this.#head, this.#head + n);
			this.#drop(n);
			return out;
		}
		return this.#copy(n, true);
	}
	clear() {
		this.#chunks = [];
		this.#head = 0;
		this.length = 0;
	}
	#copy(n, consume) {
		const out = new Uint8Array(n);
		let o = 0, i = 0, pos = this.#head;
		while (o < n) {
			const c = this.#chunks[i++];
			const k = Math.min(n - o, c.length - pos);
			out.set(c.subarray(pos, pos + k), o);
			o += k;
			pos = 0;
		}
		if (consume) this.#drop(n);
		return out;
	}
	#drop(n) {
		this.length -= n;
		while (n > 0) {
			const avail = this.#chunks[0].length - this.#head;
			if (n < avail) {
				this.#head += n;
				return;
			}
			n -= avail;
			this.#chunks.shift();
			this.#head = 0;
		}
	}
};
const CONNECT_ATTEMPT_MS = 2500;
function widenConnectAttempts() {
	const net = globalThis.process?.getBuiltinModule?.("node:net");
	try {
		if (net?.getDefaultAutoSelectFamilyAttemptTimeout && net.getDefaultAutoSelectFamilyAttemptTimeout() < 2500) net.setDefaultAutoSelectFamilyAttemptTimeout?.(CONNECT_ATTEMPT_MS);
	} catch {}
}
var ControlError = class extends Error {
	name = "ControlError";
	status;
	constructor(message, status = 0) {
		super(message);
		this.status = status;
	}
};
function newControlState() {
	return {
		machineKey: keyToText("privkey", randomBytes(32)),
		nodeKey: keyToText("privkey", randomBytes(32)),
		discoKey: keyToText("privkey", randomBytes(32))
	};
}
function controlWebSocketURL(controlURL) {
	const u = new URL(controlURL);
	if (u.protocol === "http:" && u.port && u.port !== "80") return `ws://${u.host}/ts2021`;
	if (u.protocol === "https:") return `wss://${u.host}/ts2021`;
	return `wss://${u.hostname}/ts2021`;
}
const MAX_MAP_MESSAGE = 256 << 20;
const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();
var ControlClient = class {
	controlURL;
	#opts;
	#log;
	#fetch;
	#capver;
	#authority;
	#state;
	#hostinfo;
	#endpoints = [];
	#serverKey = null;
	#conn = null;
	#dialing = null;
	#netmap = null;
	#status = "idle";
	#listeners = /* @__PURE__ */ new Map();
	#run = null;
	#loop = null;
	#loginPromise = null;
	#lastPopURL = "";
	#stopped = false;
	#polled = false;
	constructor(opts) {
		this.#opts = opts;
		widenConnectAttempts();
		this.controlURL = (opts.controlURL ?? "https://controlplane.tailscale.com").replace(/\/+$/, "");
		const u = new URL(this.controlURL);
		if (u.protocol !== "http:" && u.protocol !== "https:") throw new Error(`control: bad URL ${this.controlURL}`);
		this.#authority = u.host;
		this.#log = opts.logger ?? (() => {});
		this.#fetch = opts.fetch ?? ((...a) => globalThis.fetch(...a));
		this.#capver = opts.capabilityVersion ?? 130;
		this.#state = opts.state ? { ...opts.state } : newControlState();
		if (this.#state.controlURL && this.#state.controlURL !== this.controlURL) this.#state.authorized = false;
		this.#state.controlURL = this.controlURL;
		keyFromText(this.#state.machineKey, "privkey");
		keyFromText(this.#state.nodeKey, "privkey");
		keyFromText(this.#state.discoKey, "privkey");
		this.#hostinfo = {
			IPNVersion: "1.80.0-unkernel",
			OS: "js",
			GoArch: "wasm",
			Hostname: opts.hostname,
			...opts.tags?.length ? { RequestTags: opts.tags } : {},
			...opts.hostinfo
		};
	}
	get state() {
		return structuredClone(this.#state);
	}
	get netmap() {
		return this.#netmap;
	}
	get status() {
		return this.#status;
	}
	get nodePrivateKey() {
		return keyFromText(this.#state.nodeKey, "privkey");
	}
	get nodePublicKey() {
		return x25519Public(this.nodePrivateKey);
	}
	get nodeKey() {
		return keyToText("nodekey", this.nodePublicKey);
	}
	get discoPrivateKey() {
		return keyFromText(this.#state.discoKey, "privkey");
	}
	get discoPublicKey() {
		return x25519Public(this.discoPrivateKey);
	}
	get machineKey() {
		return keyToText("mkey", x25519Public(keyFromText(this.#state.machineKey, "privkey")));
	}
	get hostinfo() {
		return structuredClone(this.#hostinfo);
	}
	on(event, fn) {
		let set = this.#listeners.get(event);
		if (!set) this.#listeners.set(event, set = /* @__PURE__ */ new Set());
		set.add(fn);
		return () => void set.delete(fn);
	}
	#emit(event, ...args) {
		for (const fn of this.#listeners.get(event) ?? []) try {
			fn(...args);
		} catch (e) {
			this.#log(`control: ${event} listener threw: ${e?.message ?? e}`);
		}
	}
	#setStatus(s) {
		if (this.#status === s) return;
		this.#status = s;
		this.#log(`control: ${s}`);
		this.#emit("status", s);
	}
	#saveState() {
		this.#emit("state", this.state);
	}
	waitForNetMap(pred = () => true, opts = {}) {
		if (this.#netmap && pred(this.#netmap)) return Promise.resolve(this.#netmap);
		return new Promise((resolve, reject) => {
			let timer;
			const off = this.on("netmap", (nm) => {
				if (!pred(nm)) return;
				done();
				resolve(nm);
			});
			const onAbort = () => {
				done();
				reject(opts.signal.reason);
			};
			const done = () => {
				off();
				clearTimeout(timer);
				opts.signal?.removeEventListener("abort", onAbort);
			};
			if (opts.timeout) timer = setTimeout(() => {
				done();
				reject(new ControlError(`control: no matching netmap in ${opts.timeout} ms`));
			}, opts.timeout);
			opts.signal?.addEventListener("abort", onAbort, { once: true });
		});
	}
	async #controlKey(signal) {
		if (this.#serverKey) return this.#serverKey;
		if (this.#opts.controlPublicKey) return this.#serverKey = keyFromText(this.#opts.controlPublicKey, "mkey");
		const res = await this.#fetch(`${this.controlURL}/key?v=${this.#capver}`, { signal });
		if (!res.ok) throw new ControlError(`control: GET /key: HTTP ${res.status}`, res.status);
		const keys = await res.json();
		if (!keys.publicKey) throw new ControlError("control: server has no Noise key (too old?)");
		this.#serverKey = keyFromText(keys.publicKey, "mkey");
		return this.#serverKey;
	}
	async #connection(signal) {
		if (this.#stopped) throw new ControlError("control: stopped");
		if (this.#conn && !this.#conn.h2.closed && !this.#conn.noise.closed) return this.#conn;
		this.#dialing ??= this.#dial(signal).finally(() => this.#dialing = null);
		return this.#dialing;
	}
	async #dial(signal) {
		const controlPublicKey = await this.#controlKey(signal);
		let noise;
		try {
			noise = await dialNoise({
				url: controlWebSocketURL(this.controlURL),
				machinePrivateKey: keyFromText(this.#state.machineKey, "privkey"),
				controlPublicKey,
				protocolVersion: this.#capver,
				WebSocket: this.#opts.WebSocket,
				signal
			});
		} catch (e) {
			if (e instanceof NoiseError) this.#serverKey = null;
			throw e;
		}
		const h2 = new H2Connection({
			write: (d) => noise.write(d),
			close: () => noise.close()
		}, { logger: this.#log });
		noise.ondata = (d) => h2.receive(d);
		noise.onclose = (err) => h2.transportClosed(err);
		const conn = {
			noise,
			h2,
			early: noise.earlyPayload
		};
		if (this.#stopped) {
			h2.close();
			noise.close();
			throw new ControlError("control: stopped");
		}
		h2.onclose = (err) => {
			if (err) this.#log(`control: connection closed: ${err.message}`);
			if (this.#conn === conn) this.#conn = null;
		};
		this.#conn = conn;
		this.#log(`control: connected to ${this.controlURL}`);
		return conn;
	}
	async #post(path, body, signal) {
		const json = textEncoder.encode(JSON.stringify(body));
		const headers = [["content-type", "application/json"]];
		const old = this.#state.oldNodeKey ? keyToText("nodekey", x25519Public(keyFromText(this.#state.oldNodeKey, "privkey"))) : "";
		if (old && path === "/machine/register") headers.push(["ts-lb", old]);
		headers.push(["ts-lb", this.nodeKey]);
		for (let attempt = 0;; attempt++) {
			const conn = await this.#connection(signal);
			try {
				return await conn.h2.request({
					method: "POST",
					path,
					authority: this.#authority,
					headers,
					body: json,
					signal
				});
			} catch (e) {
				if (attempt === 0 && e instanceof H2Error && e.retryable) continue;
				throw e;
			}
		}
	}
	login(opts = {}) {
		this.#loginPromise ??= this.#login(opts.signal).finally(() => this.#loginPromise = null);
		return this.#loginPromise;
	}
	async #login(signal) {
		this.#setStatus("registering");
		let followup = "";
		let rotated = false;
		for (;;) {
			signal?.throwIfAborted();
			const resp = await this.#register({
				followup,
				signal
			});
			if (resp.Error) throw new ControlError(`control: register: ${resp.Error}`);
			if (resp.NodeKeyExpired) {
				if (rotated) throw new ControlError("control: register: new node key reported expired");
				this.#log("control: node key expired, rotating");
				rotated = true;
				this.#state.oldNodeKey = this.#state.nodeKey;
				this.#state.nodeKey = keyToText("privkey", randomBytes(32));
				this.#state.authorized = false;
				this.#saveState();
				followup = "";
				continue;
			}
			if (resp.AuthURL) {
				if (resp.AuthURL !== followup) {
					this.#setStatus("needs-login");
					this.#emit("authurl", resp.AuthURL);
				} else await sleep(1e3, signal);
				followup = resp.AuthURL;
				continue;
			}
			delete this.#state.oldNodeKey;
			this.#state.authorized = true;
			const user = resp.User ?? {};
			const login = resp.Login ?? {};
			this.#state.user = {
				id: user.ID,
				loginName: login.LoginName,
				displayName: login.DisplayName ?? user.DisplayName
			};
			this.#saveState();
			const machineAuthorized = resp.MachineAuthorized !== false;
			this.#setStatus(machineAuthorized ? "idle" : "needs-machine-auth");
			return {
				machineAuthorized,
				user: resp.User,
				login: resp.Login
			};
		}
	}
	async #register(o) {
		const req = {
			Version: this.#capver,
			NodeKey: this.nodeKey,
			OldNodeKey: this.#state.oldNodeKey ? keyToText("nodekey", x25519Public(keyFromText(this.#state.oldNodeKey, "privkey"))) : ZERO_NODE_KEY,
			Hostinfo: this.#hostinfo,
			Timestamp: (/* @__PURE__ */ new Date(Math.round(Date.now() / 1e3) * 1e3)).toISOString().replace(".000Z", "Z")
		};
		if (o.followup) req.Followup = o.followup;
		else if (this.#opts.authKey && !o.expiry) req.Auth = { AuthKey: this.#opts.authKey };
		if (o.expiry) req.Expiry = o.expiry;
		if (this.#opts.ephemeral) req.Ephemeral = true;
		const res = await this.#post("/machine/register", req, o.signal);
		const text = await res.text();
		if (res.status !== 200) throw new ControlError(`control: register: HTTP ${res.status}: ${text.trim().slice(0, 200)}`, res.status);
		try {
			return JSON.parse(text);
		} catch {
			throw new ControlError(`control: register: bad response ${JSON.stringify(text.slice(0, 100))}`);
		}
	}
	async logout() {
		const resp = await this.#register({ expiry: "0001-01-01T00:02:03Z" });
		if (resp.Error) throw new ControlError(`control: logout: ${resp.Error}`);
		this.#state.authorized = false;
		this.#saveState();
	}
	#mapRequest(stream, omitPeers) {
		const req = {
			Version: this.#capver,
			Compress: "",
			KeepAlive: stream,
			NodeKey: this.nodeKey,
			DiscoKey: keyToText("discokey", this.discoPublicKey),
			Stream: stream,
			Hostinfo: this.#hostinfo
		};
		if (omitPeers) req.OmitPeers = true;
		if (this.#endpoints.length) {
			req.Endpoints = this.#endpoints;
			req.EndpointTypes = this.#endpoints.map(() => 0);
		}
		return req;
	}
	async sendUpdate(signal) {
		const res = await this.#post("/machine/map", this.#mapRequest(false, true), signal);
		const body = await res.bytes();
		if (res.status !== 200) throw new ControlError(`control: map update: HTTP ${res.status}: ${textDecoder.decode(body).trim().slice(0, 200)}`, res.status);
	}
	async updateHostinfo(patch) {
		this.#hostinfo = {
			...this.#hostinfo,
			...patch
		};
		if (this.#state.authorized) await this.sendUpdate(this.#run?.signal);
	}
	async updateNetInfo(patch) {
		await this.updateHostinfo({ NetInfo: {
			...this.#hostinfo.NetInfo,
			...patch
		} });
	}
	async setPreferredDERP(region, latency) {
		await this.updateNetInfo(latency ? {
			PreferredDERP: region,
			DERPLatency: latency
		} : { PreferredDERP: region });
		if (this.#state.homeDERP !== region) {
			this.#state.homeDERP = region;
			this.#saveState();
		}
	}
	async setEndpoints(endpoints) {
		this.#endpoints = [...endpoints];
		if (this.#state.authorized) await this.sendUpdate(this.#run?.signal);
	}
	async fetchNetMap(signal) {
		const res = await this.#post("/machine/map", this.#mapRequest(false, false), signal);
		const body = await res.bytes();
		if (res.status !== 200) throw new ControlError(`control: map: HTTP ${res.status}: ${textDecoder.decode(body).trim().slice(0, 200)}`, res.status);
		const session = new MapSession();
		for (const msg of splitMapMessages(body)) session.apply(decodeMapMessage(msg));
		const nm = session.netmap();
		if (!nm) throw new ControlError(body.length ? "control: map response without this node" : "control: empty map response (the server only streams maps)");
		return nm;
	}
	start() {
		if (this.#run) return;
		this.#stopped = false;
		const run = new AbortController();
		this.#run = run;
		this.#loop = this.#runLoop(run.signal).finally(() => {
			if (this.#run === run) this.#run = null;
		});
	}
	async stop() {
		this.#stopped = true;
		const run = this.#run;
		this.#run = null;
		run?.abort(new ControlError("control: stopped"));
		const conn = this.#conn;
		this.#conn = null;
		conn?.h2.close();
		conn?.noise.close();
		await this.#loop?.catch(() => {});
		await this.#dialing?.catch(() => {});
		this.#loop = null;
		this.#setStatus("stopped");
	}
	async #runLoop(signal) {
		const min = this.#opts.backoff?.min ?? 1e3;
		const max = this.#opts.backoff?.max ?? 3e4;
		let delay = min;
		while (!signal.aborted) {
			this.#polled = false;
			try {
				if (!this.#state.authorized) await this.login({ signal });
				await this.#poll(signal);
			} catch (e) {
				if (signal.aborted) break;
				const err = e;
				this.#log(`control: ${err.message}`);
				this.#emit("error", err);
				if (err instanceof ControlError && (err.status === 401 || err.status === 403 || err.status === 404)) {
					this.#state.authorized = false;
					this.#saveState();
				}
			}
			if (signal.aborted) break;
			if (this.#polled) delay = min;
			this.#setStatus("backoff");
			const jittered = delay * (.75 + Math.random() * .5);
			this.#log(`control: reconnecting in ${Math.round(jittered)} ms`);
			await sleep(jittered, signal).catch(() => {});
			delay = Math.min(delay * 2, max);
		}
	}
	async #poll(signal) {
		this.#setStatus("connecting");
		const stream = new AbortController();
		const onAbort = () => stream.abort(signal.reason);
		signal.addEventListener("abort", onAbort, { once: true });
		const watchdogMs = this.#opts.watchdog ?? 12e4;
		let watchdog;
		const pet = () => {
			clearTimeout(watchdog);
			watchdog = setTimeout(() => {
				stream.abort(new ControlError(`control: no map message in ${watchdogMs} ms`));
				this.#conn?.h2.transportClosed(new ControlError("control: connection stalled"));
			}, watchdogMs);
		};
		let progressed = false;
		try {
			pet();
			const res = await this.#post("/machine/map", this.#mapRequest(true, false), stream.signal);
			if (res.status !== 200) {
				const text = await res.text().catch(() => "");
				throw new ControlError(`control: map: HTTP ${res.status}: ${text.trim().slice(0, 200)}`, res.status);
			}
			const session = new MapSession();
			const reader = res.body.getReader();
			const q = new ChunkQueue();
			for (;;) {
				const { value, done } = await reader.read();
				if (done) break;
				pet();
				q.push(value);
				while (q.length >= 4) {
					const h = q.peek(4);
					const len = (h[0] | h[1] << 8 | h[2] << 16 | h[3] << 24) >>> 0;
					if (len > MAX_MAP_MESSAGE) throw new ControlError(`control: map message of ${len} bytes`);
					if (q.length - 4 < len) break;
					q.take(4);
					const msg = q.take(len);
					if (!progressed) {
						progressed = true;
						this.#polled = true;
						this.#setStatus("polling");
					}
					this.#onMapResponse(session, decodeMapMessage(msg));
				}
			}
			if (stream.signal.aborted) throw stream.signal.reason;
			this.#log("control: map stream ended");
			return progressed;
		} catch (e) {
			if (stream.signal.aborted && !signal.aborted) throw stream.signal.reason;
			throw e;
		} finally {
			clearTimeout(watchdog);
			signal.removeEventListener("abort", onAbort);
			if (!stream.signal.aborted) stream.abort();
		}
	}
	#onMapResponse(session, resp) {
		try {
			this.#opts.onMapResponse?.(resp);
		} catch {}
		if (resp.PopBrowserURL && resp.PopBrowserURL !== this.#lastPopURL) {
			this.#lastPopURL = resp.PopBrowserURL;
			this.#emit("popbrowser", resp.PopBrowserURL);
		}
		if (resp.PingRequest) this.#answerPing(resp.PingRequest);
		if (!session.apply(resp)) return;
		const nm = session.netmap();
		if (!nm) return;
		if (nm.self.MachineAuthorized === false) this.#setStatus("needs-machine-auth");
		else this.#setStatus("polling");
		this.#netmap = nm;
		this.#emit("netmap", nm);
		if (nm.expired) throw new ControlError("control: node key expired", 401);
	}
	async #answerPing(pr) {
		if (!pr.URL || pr.Types) return;
		try {
			if (pr.URLIsNoise) {
				const u = new URL(pr.URL);
				await (await (await this.#connection()).h2.request({
					method: "HEAD",
					path: u.pathname + u.search,
					authority: this.#authority
				})).body.cancel().catch(() => {});
			} else await this.#fetch(pr.URL, { method: "HEAD" });
		} catch (e) {
			this.#log(`control: ping answer failed: ${e?.message ?? e}`);
		}
	}
};
function splitMapMessages(body) {
	const out = [];
	let p = 0;
	while (body.length - p >= 4) {
		const len = (body[p] | body[p + 1] << 8 | body[p + 2] << 16 | body[p + 3] << 24) >>> 0;
		if (body.length - p - 4 < len) throw new ControlError("control: truncated map message");
		out.push(body.subarray(p + 4, p + 4 + len));
		p += 4 + len;
	}
	return out;
}
function decodeMapMessage(msg) {
	if (msg[0] === 40 && msg[1] === 181 && msg[2] === 47 && msg[3] === 253) throw new ControlError("control: map message is zstd-compressed although Compress was empty");
	try {
		return JSON.parse(textDecoder.decode(msg));
	} catch {
		throw new ControlError(`control: bad map message ${JSON.stringify(textDecoder.decode(msg.subarray(0, 80)))}`);
	}
}
function sleep(ms, signal) {
	return new Promise((resolve, reject) => {
		if (signal?.aborted) return reject(signal.reason);
		const t = setTimeout(() => {
			signal?.removeEventListener("abort", onAbort);
			resolve();
		}, ms);
		const onAbort = () => {
			clearTimeout(t);
			reject(signal.reason);
		};
		signal?.addEventListener("abort", onAbort, { once: true });
	});
}
const DERP_MAGIC = new Uint8Array([
	68,
	69,
	82,
	80,
	240,
	159,
	148,
	145
]);
const HEADER = 5;
const KEY_LEN$1 = 32;
const NONCE_LEN$1 = 24;
const MAX_FRAME = 1 << 20;
const MAX_RESTART_DELAY = 6e4;
const MAX_MESSAGE = 16384;
var DerpClient = class {
	publicKey;
	#urls;
	#urlIndex = 0;
	#priv;
	#opts;
	#WS;
	#ws = null;
	#state = "idle";
	#serverKey = null;
	#serverInfo = null;
	#shared = null;
	#loggedIn = false;
	#preferred;
	#closed = false;
	#attempt = 0;
	#nextDelay = -1;
	#reconnectTimer;
	#watchdog;
	#lastRecv = 0;
	#rest = new ChunkQueue();
	#blobChain = Promise.resolve();
	#pings = /* @__PURE__ */ new Map();
	#waiters = [];
	constructor(opts) {
		if (opts.privateKey.length !== 32) throw new Error("derp: private key must be 32 bytes");
		const WS = opts.WebSocket ?? globalThis.WebSocket;
		if (!WS) throw new Error("derp: no WebSocket implementation");
		this.#WS = WS;
		this.#opts = opts;
		this.#urls = [opts.url, ...opts.fallbackURLs ?? []];
		this.#priv = opts.privateKey.slice();
		this.publicKey = x25519Public(this.#priv);
		this.#preferred = !!opts.preferred;
		widenConnectAttempts();
	}
	get state() {
		return this.#state;
	}
	get url() {
		return this.#urls[this.#urlIndex];
	}
	get serverKey() {
		return this.#serverKey;
	}
	get serverInfo() {
		return this.#serverInfo;
	}
	start() {
		if (this.#closed || this.#ws || this.#reconnectTimer !== void 0) return;
		this.#open();
	}
	ready(timeoutMs = 0) {
		if (this.#state === "connected") return Promise.resolve();
		if (this.#closed) return Promise.reject(/* @__PURE__ */ new Error("derp: closed"));
		this.start();
		return new Promise((resolve, reject) => {
			let timer;
			const w = {
				resolve: () => {
					clearTimeout(timer);
					resolve();
				},
				reject: (e) => {
					clearTimeout(timer);
					reject(e);
				}
			};
			this.#waiters.push(w);
			if (timeoutMs > 0) timer = setTimeout(() => {
				const i = this.#waiters.indexOf(w);
				if (i >= 0) {
					this.#waiters.splice(i, 1);
					reject(/* @__PURE__ */ new Error(`derp: not connected after ${timeoutMs} ms`));
				}
			}, timeoutMs);
		});
	}
	send(dst, packet) {
		const ws = this.#ws;
		if (!ws || !this.#loggedIn || ws.readyState !== 1) return false;
		if (dst.length !== KEY_LEN$1 || packet.length > 65536) return false;
		if (ws.bufferedAmount > (this.#opts.maxBufferedAmount ?? 4 << 20)) return false;
		const len = KEY_LEN$1 + packet.length;
		const f = new Uint8Array(HEADER + len);
		f[0] = 4;
		putU32BE$1(f, 1, len);
		f.set(dst, HEADER);
		f.set(packet, 37);
		if (f.length <= MAX_MESSAGE) return this.#write(f);
		for (let o = 0; o < f.length; o += MAX_MESSAGE) if (!this.#write(f.subarray(o, o + MAX_MESSAGE))) return false;
		return true;
	}
	notePreferred(preferred) {
		this.#preferred = preferred;
		if (this.#loggedIn) this.#sendNotePreferred();
	}
	ping(timeoutMs = 5e3) {
		if (!this.#loggedIn) return Promise.reject(/* @__PURE__ */ new Error("derp: not connected"));
		const data = randomBytes(8);
		const key = hex$3(data);
		return new Promise((resolve, reject) => {
			const timer = setTimeout(() => {
				this.#pings.delete(key);
				reject(/* @__PURE__ */ new Error("derp: ping timeout"));
			}, timeoutMs);
			this.#pings.set(key, {
				start: Date.now(),
				resolve: (rtt) => {
					clearTimeout(timer);
					resolve(rtt);
				},
				reject: (e) => {
					clearTimeout(timer);
					reject(e);
				}
			});
			this.#write(frame(18, data));
		});
	}
	close() {
		if (this.#closed) return;
		this.#closed = true;
		if (this.#reconnectTimer !== void 0) clearTimeout(this.#reconnectTimer);
		this.#reconnectTimer = void 0;
		this.#teardown("closed");
		this.#setState("closed");
		const err = /* @__PURE__ */ new Error("derp: closed");
		for (const w of this.#waiters.splice(0)) w.reject(err);
		this.#priv.fill(0);
	}
	#open() {
		this.#setState("connecting", this.url);
		let ws;
		try {
			ws = new this.#WS(this.url, ["derp"]);
		} catch (err) {
			this.#lost(`connect failed: ${String(err)}`);
			return;
		}
		ws.binaryType = "arraybuffer";
		this.#ws = ws;
		this.#rest.clear();
		this.#loggedIn = false;
		this.#serverKey = null;
		this.#shared = null;
		this.#lastRecv = Date.now();
		this.#armWatchdog();
		ws.onopen = () => {
			if (this.#ws === ws) this.#log("websocket open");
		};
		ws.onmessage = (ev) => {
			if (this.#ws !== ws) return;
			const d = ev.data;
			if (d instanceof ArrayBuffer) this.#feed(new Uint8Array(d));
			else if (ArrayBuffer.isView(d)) this.#feed(new Uint8Array(d.buffer, d.byteOffset, d.byteLength));
			else if (typeof Blob !== "undefined" && d instanceof Blob) this.#blobChain = this.#blobChain.then(async () => {
				const b = new Uint8Array(await d.arrayBuffer());
				if (this.#ws === ws) this.#feed(b);
			});
			else this.#lost("non-binary message");
		};
		ws.onerror = () => {
			if (this.#ws === ws) this.#log("websocket error");
		};
		ws.onclose = (ev) => {
			if (this.#ws !== ws) return;
			this.#ws = null;
			this.#lost(`websocket closed${ev?.code ? ` (${ev.code}${ev.reason ? ` ${ev.reason}` : ""})` : ""}`);
		};
	}
	#teardown(reason) {
		const ws = this.#ws;
		this.#ws = null;
		this.#loggedIn = false;
		this.#rest.clear();
		if (this.#watchdog !== void 0) clearTimeout(this.#watchdog);
		this.#watchdog = void 0;
		if (ws) {
			ws.onopen = ws.onmessage = ws.onerror = ws.onclose = null;
			try {
				ws.close(1e3, reason.slice(0, 100));
			} catch {}
		}
		const err = /* @__PURE__ */ new Error(`derp: ${reason}`);
		for (const p of this.#pings.values()) p.reject(err);
		this.#pings.clear();
	}
	#lost(reason) {
		if (this.#closed) return;
		const wasUp = this.#state === "connected";
		this.#teardown(reason);
		this.#log(reason);
		if (!wasUp && this.#urls.length > 1) this.#urlIndex = (this.#urlIndex + 1) % this.#urls.length;
		this.#setState("disconnected", reason);
		if (this.#opts.reconnect === false) return;
		let delay = this.#nextDelay;
		this.#nextDelay = -1;
		if (delay < 0) {
			const min = this.#opts.minBackoff ?? 500;
			const max = this.#opts.maxBackoff ?? 3e4;
			const base = Math.min(max, min * 2 ** Math.min(this.#attempt, 16));
			delay = base / 2 + Math.random() * (base / 2);
		}
		this.#attempt++;
		this.#reconnectTimer = setTimeout(() => {
			this.#reconnectTimer = void 0;
			if (!this.#closed) this.#open();
		}, delay);
	}
	#armWatchdog() {
		const timeout = this.#opts.readTimeout ?? 12e4;
		if (timeout <= 0) return;
		const check = () => {
			this.#watchdog = void 0;
			if (!this.#ws) return;
			const idle = Date.now() - this.#lastRecv;
			if (idle >= timeout) this.#lost(`no data for ${Math.round(idle / 1e3)} s`);
			else this.#watchdog = setTimeout(check, timeout - idle);
		};
		this.#watchdog = setTimeout(check, timeout);
	}
	#write(f) {
		try {
			this.#ws.send(f);
			return true;
		} catch (err) {
			this.#lost(`send failed: ${String(err)}`);
			return false;
		}
	}
	#setState(s, detail) {
		if (this.#state === s && s !== "disconnected") return;
		this.#state = s;
		try {
			this.#opts.onState?.(s, detail);
		} catch (err) {
			this.#log(`onState threw: ${String(err)}`);
		}
	}
	#log(msg) {
		this.#opts.log?.(`derp ${this.url}: ${msg}`);
	}
	#feed(chunk) {
		this.#lastRecv = Date.now();
		const ws = this.#ws;
		const q = this.#rest;
		if (!q.length) {
			let p = 0;
			while (chunk.length - p >= HEADER) {
				const len = u32BE$1(chunk, p + 1);
				if (len > MAX_FRAME) return this.#lost(`frame of ${len} bytes`);
				if (chunk.length - p - HEADER < len) break;
				const type = chunk[p];
				const payload = chunk.subarray(p + HEADER, p + HEADER + len);
				p += HEADER + len;
				this.#frame(type, payload);
				if (this.#ws !== ws || !ws) return;
			}
			if (p < chunk.length) q.push(chunk.subarray(p));
			return;
		}
		q.push(chunk);
		while (q.length >= HEADER) {
			const len = u32BE$1(q.peek(HEADER), 1);
			if (len > MAX_FRAME) return this.#lost(`frame of ${len} bytes`);
			if (q.length - HEADER < len) break;
			const f = q.take(HEADER + len);
			this.#frame(f[0], f.subarray(HEADER));
			if (this.#ws !== ws || !ws) return;
		}
	}
	#frame(type, b) {
		if (!this.#serverKey) {
			if (type !== 1 || b.length < DERP_MAGIC.length + KEY_LEN$1 || !prefixEq(b, DERP_MAGIC)) {
				this.#lost("invalid server greeting");
				return;
			}
			this.#serverKey = b.slice(DERP_MAGIC.length, DERP_MAGIC.length + KEY_LEN$1);
			this.#shared = naclBoxBeforeNm(this.#serverKey, this.#priv);
			this.#sendClientInfo();
			return;
		}
		switch (type) {
			case 5:
				if (b.length < KEY_LEN$1) return;
				try {
					this.#opts.onPacket?.(b.subarray(0, KEY_LEN$1), b.subarray(KEY_LEN$1));
				} catch (err) {
					this.#log(`onPacket threw: ${String(err)}`);
				}
				return;
			case 6: return;
			case 18:
				if (b.length >= 8) this.#write(frame(19, b.subarray(0, 8)));
				return;
			case 19: {
				if (b.length < 8) return;
				const key = hex$3(b.subarray(0, 8));
				const p = this.#pings.get(key);
				if (p) {
					this.#pings.delete(key);
					p.resolve(Date.now() - p.start);
				}
				return;
			}
			case 3:
				this.#serverInfoFrame(b);
				return;
			case 8:
				if (b.length >= KEY_LEN$1) this.#opts.onPeerGone?.(b.slice(0, KEY_LEN$1), b.length > KEY_LEN$1 ? b[KEY_LEN$1] : 0);
				return;
			case 9:
				if (b.length >= KEY_LEN$1) this.#opts.onPeerPresent?.(b.slice(0, KEY_LEN$1));
				return;
			case 20: {
				const problem = new TextDecoder().decode(b);
				this.#log(problem ? `health: ${problem}` : "healthy");
				this.#opts.onHealth?.(problem);
				return;
			}
			case 21: {
				if (b.length < 8) return;
				const reconnectIn = Math.min(u32BE$1(b, 0), MAX_RESTART_DELAY);
				this.#log(`server restarting, reconnect in ${reconnectIn} ms (try for ${u32BE$1(b, 4)} ms)`);
				this.#nextDelay = reconnectIn;
				this.#attempt = 0;
				return;
			}
			default: return;
		}
	}
	#sendClientInfo() {
		const info = {
			version: 2,
			CanAckPings: true
		};
		if (this.#opts.appName) info.AppName = this.#opts.appName;
		const json = new TextEncoder().encode(JSON.stringify(info));
		const nonce = randomBytes(NONCE_LEN$1);
		const box = naclBoxSealAfterNm(this.#shared, nonce, json);
		const payload = new Uint8Array(56 + box.length);
		payload.set(this.publicKey);
		payload.set(nonce, KEY_LEN$1);
		payload.set(box, 56);
		if (this.#write(frame(2, payload))) this.#loggedIn = true;
	}
	#serverInfoFrame(b) {
		if (b.length < NONCE_LEN$1) {
			this.#lost("short server info");
			return;
		}
		const msg = naclBoxOpenAfterNm(this.#shared, b.subarray(0, NONCE_LEN$1), b.subarray(NONCE_LEN$1));
		if (!msg) {
			this.#lost("server info does not open");
			return;
		}
		try {
			this.#serverInfo = JSON.parse(new TextDecoder().decode(msg));
		} catch {
			this.#serverInfo = {};
		}
		this.#attempt = 0;
		if (this.#preferred) this.#sendNotePreferred();
		this.#log(`connected, server key ${hex$3(this.#serverKey).slice(0, 16)}`);
		this.#setState("connected");
		for (const w of this.#waiters.splice(0)) w.resolve();
	}
	#sendNotePreferred() {
		this.#write(frame(7, new Uint8Array([this.#preferred ? 1 : 0])));
	}
};
function frame(type, payload) {
	const f = new Uint8Array(HEADER + payload.length);
	f[0] = type;
	putU32BE$1(f, 1, payload.length);
	f.set(payload, HEADER);
	return f;
}
function u32BE$1(b, o) {
	return (b[o] << 24 | b[o + 1] << 16 | b[o + 2] << 8 | b[o + 3]) >>> 0;
}
function putU32BE$1(b, o, v) {
	b[o] = v >>> 24 & 255;
	b[o + 1] = v >>> 16 & 255;
	b[o + 2] = v >>> 8 & 255;
	b[o + 3] = v & 255;
}
function prefixEq(b, p) {
	for (let i = 0; i < p.length; i++) if (b[i] !== p[i]) return false;
	return true;
}
function hex$3(b) {
	let s = "";
	for (let i = 0; i < b.length; i++) s += b[i].toString(16).padStart(2, "0");
	return s;
}
const DISCO_MAGIC = new Uint8Array([
	84,
	83,
	240,
	159,
	146,
	172
]);
const KEY_LEN = 32;
const NONCE_LEN = 24;
const HEADER_LEN = DISCO_MAGIC.length + KEY_LEN + NONCE_LEN;
const EP_LEN = 18;
function looksLikeDisco(p) {
	if (p.length < HEADER_LEN) return false;
	for (let i = 0; i < DISCO_MAGIC.length; i++) if (p[i] !== DISCO_MAGIC[i]) return false;
	return true;
}
function discoSender(p) {
	return looksLikeDisco(p) ? p.subarray(DISCO_MAGIC.length, DISCO_MAGIC.length + KEY_LEN) : null;
}
function derpMagicAddr(regionId) {
	return {
		ip: v4Mapped(127, 3, 3, 40),
		port: regionId & 65535
	};
}
function v4Mapped(a, b, c, d) {
	return new Uint8Array([
		0,
		0,
		0,
		0,
		0,
		0,
		0,
		0,
		0,
		0,
		255,
		255,
		a,
		b,
		c,
		d
	]);
}
var DiscoKey = class {
	publicKey;
	stats = { sharedKeys: 0 };
	#priv;
	#shared = /* @__PURE__ */ new Map();
	constructor(privateKey = randomBytes(32)) {
		this.#priv = privateKey.slice();
		this.publicKey = x25519Public(this.#priv);
	}
	#key(peer) {
		const id = hex$2(peer);
		let k = this.#shared.get(id);
		if (k) this.#shared.delete(id);
		else {
			if (this.#shared.size >= 1024) this.#shared.delete(this.#shared.keys().next().value);
			k = naclBoxBeforeNm(peer, this.#priv);
			this.stats.sharedKeys++;
		}
		this.#shared.set(id, k);
		return k;
	}
	open(p, from) {
		const sender = discoSender(p);
		if (!sender || from && !sameBytes(sender, from)) return null;
		const nonce = p.subarray(DISCO_MAGIC.length + KEY_LEN, HEADER_LEN);
		const payload = naclBoxOpenAfterNm(this.#key(sender), nonce, p.subarray(HEADER_LEN));
		if (!payload) return null;
		const message = parseDiscoMessage(payload);
		return message && {
			sender: sender.slice(),
			message
		};
	}
	seal(peer, payload) {
		const nonce = randomBytes(NONCE_LEN);
		const box = naclBoxSealAfterNm(this.#key(peer), nonce, payload);
		const out = new Uint8Array(HEADER_LEN + box.length);
		out.set(DISCO_MAGIC);
		out.set(this.publicKey, DISCO_MAGIC.length);
		out.set(nonce, DISCO_MAGIC.length + KEY_LEN);
		out.set(box, HEADER_LEN);
		return out;
	}
	answerPing(p, src, from) {
		const m = this.open(p, from);
		if (!m || m.message.type !== "ping") return null;
		return {
			sender: m.sender,
			ping: m.message,
			pong: this.seal(m.sender, encodePong(m.message.txid, src))
		};
	}
};
function parseDiscoMessage(p) {
	if (p.length < 2) return null;
	const type = p[0];
	const version = p[1];
	const body = p.subarray(2);
	if (type === 1) {
		if (body.length < 12) return null;
		let nodeKey = null;
		let padding = body.length - 12;
		if (body.length >= 44) {
			const k = body.subarray(12, 44);
			if (k.some((b) => b !== 0)) {
				nodeKey = k.slice();
				padding -= KEY_LEN;
			}
		}
		return {
			type: "ping",
			txid: body.slice(0, 12),
			nodeKey,
			padding
		};
	}
	if (type === 2) {
		if (body.length < 30) return null;
		return {
			type: "pong",
			txid: body.slice(0, 12),
			src: readEndpoint(body, 12)
		};
	}
	if (type === 3) {
		const endpoints = [];
		if (version === 0 && body.length % EP_LEN === 0) for (let o = 0; o < body.length; o += EP_LEN) endpoints.push(readEndpoint(body, o));
		return {
			type: "callMeMaybe",
			endpoints
		};
	}
	return {
		type: "other",
		msgType: type,
		version,
		body: body.slice()
	};
}
function encodePong(txid, src) {
	const out = /* @__PURE__ */ new Uint8Array(32);
	out[0] = 2;
	out.set(txid.subarray(0, 12), 2);
	out.set(src.ip, 14);
	out[30] = src.port >> 8;
	out[31] = src.port & 255;
	return out;
}
function readEndpoint(b, o) {
	return {
		ip: b.slice(o, o + 16),
		port: b[o + 16] << 8 | b[o + 17]
	};
}
function hex$2(b) {
	let s = "";
	for (let i = 0; i < b.length; i++) s += b[i].toString(16).padStart(2, "0");
	return s;
}
function sameBytes(a, b) {
	if (a.length !== b.length) return false;
	for (let i = 0; i < a.length; i++) if (a[i] !== b[i]) return false;
	return true;
}
const PROTO_ICMP$1 = 1;
const PROTO_IGMP = 2;
const PROTO_TCP = 6;
const PROTO_UDP = 17;
const PROTO_ICMP6 = 58;
const PROTO_TSMP$1 = 99;
const PROTO_SCTP = 132;
const MIN_FRAG_BLOCKS = 10;
const MIN_TSMP = 7;
const DEFAULT_PROTOS = [
	PROTO_TCP,
	PROTO_UDP,
	PROTO_ICMP$1,
	PROTO_ICMP6
];
const UDP_FLOWS = 512;
const UDP_FLOW_MS = 3e5;
function parseRange4(s, bits) {
	if (s === "*") return {
		lo: 0,
		hi: 4294967295
	};
	const dash = s.indexOf("-");
	if (dash > 0) {
		const lo = parseIp4(s.slice(0, dash)), hi = parseIp4(s.slice(dash + 1));
		return lo === null || hi === null || hi < lo ? null : {
			lo,
			hi
		};
	}
	const slash = s.indexOf("/");
	const ip = parseIp4(slash < 0 ? s : s.slice(0, slash));
	if (ip === null) return null;
	const n = slash < 0 ? bits ?? 32 : Number(s.slice(slash + 1));
	if (!Number.isInteger(n) || n < 0 || n > 32) return null;
	const mask = n === 0 ? 0 : 4294967295 << 32 - n >>> 0;
	const lo = (ip & mask) >>> 0;
	return {
		lo,
		hi: (lo | ~mask) >>> 0
	};
}
function parseIp4(s) {
	const p = s.split(".");
	if (p.length !== 4) return null;
	let n = 0;
	for (const x of p) {
		if (!/^\d{1,3}$/.test(x) || Number(x) > 255) return null;
		n = n * 256 + Number(x);
	}
	return n;
}
const inRanges = (rs, ip) => rs.some((r) => ip >= r.lo && ip <= r.hi);
var PacketFilter = class {
	#rules = [];
	#local = /* @__PURE__ */ new Set();
	#udp = /* @__PURE__ */ new Map();
	stats = {
		accepted: 0,
		dropped: 0,
		lastDrop: ""
	};
	constructor(rules = [], local = []) {
		this.setRules(rules);
		this.setLocal(local);
	}
	setRules(rules) {
		const out = [];
		for (const r of rules ?? []) {
			const srcs = [];
			(r.SrcIPs ?? []).forEach((s, i) => {
				const x = parseRange4(s, r.SrcBits?.[i]);
				if (x) srcs.push(x);
			});
			const dsts = [];
			for (const d of r.DstPorts ?? []) {
				const x = parseRange4(d.IP, d.Bits);
				if (x) dsts.push({
					...x,
					first: d.Ports?.First ?? 0,
					last: d.Ports?.Last ?? 65535
				});
			}
			if (!srcs.length || !dsts.length) continue;
			const explicit = !!r.IPProto?.length;
			out.push({
				srcs,
				dsts,
				protos: new Set(explicit ? r.IPProto : DEFAULT_PROTOS),
				explicit
			});
		}
		this.#rules = out;
	}
	setLocal(addrs) {
		this.#local = new Set(addrs);
	}
	noteOutbound(ip) {
		if (ip.length < 28 || ip[0] >> 4 !== 4 || ip[9] !== PROTO_UDP && ip[9] !== PROTO_SCTP) return;
		if ((ip[6] << 8 | ip[7]) & 8191) return;
		const ihl = (ip[0] & 15) * 4;
		if (ip.length < ihl + 4) return;
		const rkey = `${ip[9]}:${u32$2(ip, 16)}:${ip[ihl + 2] << 8 | ip[ihl + 3]}>${u32$2(ip, 12)}:${ip[ihl] << 8 | ip[ihl + 1]}`;
		this.#udp.delete(rkey);
		this.#udp.set(rkey, Date.now());
		if (this.#udp.size > UDP_FLOWS) this.#udp.delete(this.#udp.keys().next().value);
	}
	allowIn(ip) {
		const why = this.check(ip);
		if (why === null) {
			this.stats.accepted++;
			return true;
		}
		this.stats.dropped++;
		this.stats.lastDrop = why;
		return false;
	}
	check(ip) {
		if (ip.length < 20 || ip[0] >> 4 !== 4) return "not IPv4";
		const ihl = (ip[0] & 15) * 4, total = ip[2] << 8 | ip[3];
		if (ip.length < total || ihl < 20 || ihl > total) return "malformed";
		const src = u32$2(ip, 12), dst = u32$2(ip, 16);
		if (dst >>> 28 === 14) return "multicast";
		if (dst >>> 16 === 43518) return "link-local";
		const proto = ip[9];
		const frag = ip[6] << 8 | ip[7], offset = frag & 8191, more = (frag & 8192) !== 0;
		const sub = total - ihl;
		if (offset) return offset < MIN_FRAG_BLOCKS ? "fragment offset inside the transport header" : null;
		if (sub < (proto === PROTO_TCP ? 20 : proto === PROTO_UDP || proto === PROTO_ICMP$1 || proto === PROTO_IGMP ? 8 : proto === PROTO_SCTP ? 12 : proto === PROTO_TSMP$1 ? MIN_TSMP : 0) || proto === PROTO_TSMP$1 && more || proto === 255) return "malformed";
		if (!this.#local.has(dst)) return "destination not allowed";
		if (proto === PROTO_TSMP$1) return null;
		if (proto === PROTO_ICMP$1) {
			const type = ip[ihl];
			if (type === 0 && ip[ihl + 1] === 0 || type === 3 || type === 11 || type === 12) return null;
			return this.#rules.some((r) => inRanges(r.srcs, src) && r.dsts.some((d) => dst >= d.lo && dst <= d.hi)) ? null : "no rule for ICMP";
		}
		if (proto === PROTO_TCP || proto === PROTO_UDP || proto === PROTO_SCTP) {
			const sport = ip[ihl] << 8 | ip[ihl + 1], dport = ip[ihl + 2] << 8 | ip[ihl + 3];
			if (proto === PROTO_TCP) {
				if ((ip[ihl + 13] & 18) !== 2) return null;
			} else {
				const key = `${proto}:${src}:${sport}>${dst}:${dport}`;
				const seen = this.#udp.get(key);
				if (seen !== void 0 && Date.now() - seen < UDP_FLOW_MS) {
					this.#udp.delete(key);
					this.#udp.set(key, Date.now());
					return null;
				}
			}
			for (const r of this.#rules) {
				if (!r.protos.has(proto) || !inRanges(r.srcs, src)) continue;
				for (const d of r.dsts) if (dst >= d.lo && dst <= d.hi && dport >= d.first && dport <= d.last) return null;
			}
			return proto === PROTO_TCP ? "no rule for TCP SYN" : proto === PROTO_UDP ? "no rule for UDP" : "no rule for SCTP";
		}
		for (const r of this.#rules) {
			if (!r.protos.has(proto) || !inRanges(r.srcs, src)) continue;
			if (r.dsts.some((d) => d.first === 0 && d.last === 65535 && dst >= d.lo && dst <= d.hi)) return null;
		}
		return `no rule for protocol ${proto}`;
	}
};
function u32$2(b, o) {
	return (b[o] << 24 | b[o + 1] << 16 | b[o + 2] << 8 | b[o + 3]) >>> 0;
}
const REKEY_AFTER_MESSAGES = 2 ** 60;
const REJECT_AFTER_MESSAGES = Number.MAX_SAFE_INTEGER;
const REJECT_AFTER_TIME = 18e4;
const REKEY_ATTEMPT_TIME = 9e4;
const REKEY_TIMEOUT = 5e3;
const KEEPALIVE_TIMEOUT = 1e4;
const HANDSHAKE_INITIATION_RATE = 20;
const MAX_TIMER_HANDSHAKES = REKEY_ATTEMPT_TIME / REKEY_TIMEOUT;
const REKEY_TIMEOUT_JITTER_MAX = 334;
const MAX_STAGED = 128;
const UNDER_LOAD_PER_SECOND = 64;
const MSG_INITIATION = 1;
const MSG_RESPONSE = 2;
const MSG_COOKIE = 3;
const MSG_TRANSPORT = 4;
const INITIATION_SIZE = 148;
const RESPONSE_SIZE = 92;
const COOKIE_SIZE = 64;
const TRANSPORT_HEADER = 16;
const TRANSPORT_MIN = 32;
const enc = new TextEncoder();
const CONSTRUCTION = enc.encode("Noise_IKpsk2_25519_ChaChaPoly_BLAKE2s");
const IDENTIFIER = enc.encode("WireGuard v1 zx2c4 Jason@zx2c4.com");
const LABEL_MAC1 = enc.encode("mac1----");
const LABEL_COOKIE = enc.encode("cookie--");
const INITIAL_CHAIN_KEY = blake2s(CONSTRUCTION);
const INITIAL_HASH = blake2s([INITIAL_CHAIN_KEY, IDENTIFIER]);
const ZERO_NONCE = /* @__PURE__ */ new Uint8Array(12);
const ZERO32 = /* @__PURE__ */ new Uint8Array(32);
const EMPTY = /* @__PURE__ */ new Uint8Array(0);
const HS_NONE = 0;
const HS_INIT_CREATED = 1;
const HS_INIT_CONSUMED = 2;
const HS_RESP_CREATED = 3;
const HS_RESP_CONSUMED = 4;
const defaultClock = {
	now: () => Date.now(),
	setTimeout: (fn, ms) => setTimeout(fn, ms),
	clearTimeout: (h) => clearTimeout(h)
};
var Timer = class {
	pending = false;
	deadline = 0;
	#clock;
	#fn;
	#handle = void 0;
	#armedAt = 0;
	constructor(clock, fn) {
		this.#clock = clock;
		this.#fn = fn;
	}
	mod(ms) {
		const d = this.#clock.now() + ms;
		this.deadline = d;
		this.pending = true;
		if (this.#handle === void 0) this.#arm(d);
		else if (this.#armedAt > d) {
			this.#clock.clearTimeout(this.#handle);
			this.#arm(d);
		}
	}
	del() {
		this.pending = false;
		if (this.#handle !== void 0) {
			this.#clock.clearTimeout(this.#handle);
			this.#handle = void 0;
		}
	}
	#arm(d) {
		this.#armedAt = d;
		this.#handle = this.#clock.setTimeout(() => this.#fire(), Math.max(0, d - this.#clock.now()));
	}
	#fire() {
		this.#handle = void 0;
		if (!this.pending) return;
		if (this.#clock.now() < this.deadline) {
			this.#arm(this.deadline);
			return;
		}
		this.pending = false;
		this.#fn();
	}
};
const RING_BLOCKS = 128;
const BLOCK_BITS = 32;
const WINDOW_SIZE = 4064;
var ReplayFilter = class {
	#last = 0;
	#ring = new Uint32Array(RING_BLOCKS);
	reset() {
		this.#last = 0;
		this.#ring.fill(0);
	}
	check(counter) {
		if (counter >= REJECT_AFTER_MESSAGES) return false;
		const block = Math.floor(counter / BLOCK_BITS);
		if (counter > this.#last) {
			const current = Math.floor(this.#last / BLOCK_BITS);
			const diff = Math.min(block - current, RING_BLOCKS);
			for (let i = current + 1; i <= current + diff; i++) this.#ring[i % RING_BLOCKS] = 0;
			this.#last = counter;
		} else if (this.#last - counter > WINDOW_SIZE) return false;
		const idx = block % RING_BLOCKS;
		const old = this.#ring[idx];
		const nw = (old | 1 << counter % BLOCK_BITS) >>> 0;
		this.#ring[idx] = nw;
		return old !== nw;
	}
};
var Handshake = class {
	state = HS_NONE;
	hash = EMPTY;
	chainKey = EMPTY;
	ephPriv = EMPTY;
	remoteEph = EMPTY;
	localIndex = 0;
	remoteIndex = 0;
	lastTimestamp = /* @__PURE__ */ new Uint8Array(12);
	lastInitiationConsumption = -1e400;
	lastSentHandshake = -1e400;
};
var Peer = class {
	publicKey;
	id;
	staticShared;
	mac1Key;
	cookieKey;
	allowedIPs = [];
	allowed4 = [];
	allowed6 = [];
	keepaliveInterval = 0;
	hs = new Handshake();
	current = null;
	previous = null;
	next = null;
	staged = [];
	cookie = null;
	cookieTime = 0;
	lastMac1 = null;
	attempts = 0;
	needAnotherKeepalive = false;
	sentLastMinuteHandshake = false;
	lastHandshake = 0;
	handshakes = 0;
	txBytes = 0;
	rxBytes = 0;
	retransmitHandshake;
	sendKeepalive;
	newHandshake;
	zeroKeyMaterial;
	persistentKeepalive;
	constructor(clock, publicKey, staticShared, handlers) {
		this.publicKey = publicKey;
		this.id = hex$1(publicKey);
		this.staticShared = staticShared;
		this.mac1Key = blake2s([LABEL_MAC1, publicKey]);
		this.cookieKey = blake2s([LABEL_COOKIE, publicKey]);
		this.retransmitHandshake = new Timer(clock, () => handlers.retransmit(this));
		this.sendKeepalive = new Timer(clock, () => handlers.keepalive(this));
		this.newHandshake = new Timer(clock, () => handlers.newHandshake(this));
		this.zeroKeyMaterial = new Timer(clock, () => handlers.zero(this));
		this.persistentKeepalive = new Timer(clock, () => handlers.persistent(this));
	}
	stopTimers() {
		this.retransmitHandshake.del();
		this.sendKeepalive.del();
		this.newHandshake.del();
		this.zeroKeyMaterial.del();
		this.persistentKeepalive.del();
	}
};
var WgDevice = class {
	publicKey;
	#priv;
	#send;
	#onPacket;
	#clock;
	#log;
	#underLoadFn;
	#mtu;
	#mac1Key;
	#cookieKey;
	#initialHash;
	#peers = /* @__PURE__ */ new Map();
	#indices = /* @__PURE__ */ new Map();
	#routes4 = [];
	#routes6 = [];
	#routeCache = /* @__PURE__ */ new Map();
	#cookieSecret = randomBytes(32);
	#cookieSecretTime;
	#loadWindow = 0;
	#loadCount = 0;
	#lastTsSec = 0;
	#lastTsNsec = 0;
	#nonce = /* @__PURE__ */ new Uint8Array(12);
	#pad = /* @__PURE__ */ new Uint8Array(2048);
	#closed = false;
	#handlers = {
		retransmit: (p) => this.#onRetransmit(p),
		keepalive: (p) => this.#onSendKeepalive(p),
		newHandshake: (p) => this.#onNewHandshake(p),
		zero: (p) => this.#onZeroKeyMaterial(p),
		persistent: (p) => this.#onPersistentKeepalive(p)
	};
	constructor(opts) {
		if (opts.privateKey.length !== 32) throw new Error("wireguard: private key must be 32 bytes");
		this.#priv = opts.privateKey.slice();
		this.publicKey = x25519Public(this.#priv);
		this.#send = opts.send;
		this.#onPacket = opts.onPacket;
		const base = opts.clock ?? defaultClock;
		this.#clock = opts.now ? {
			now: opts.now,
			setTimeout: base.setTimeout,
			clearTimeout: base.clearTimeout
		} : base;
		this.#log = opts.log;
		this.#underLoadFn = opts.underLoad;
		this.#mtu = opts.mtu ?? 1420;
		this.#mac1Key = blake2s([LABEL_MAC1, this.publicKey]);
		this.#cookieKey = blake2s([LABEL_COOKIE, this.publicKey]);
		this.#initialHash = blake2s([INITIAL_HASH, this.publicKey]);
		this.#cookieSecretTime = this.#clock.now();
	}
	get closed() {
		return this.#closed;
	}
	setPeer(publicKey, config = {}) {
		if (this.#closed) throw new Error("wireguard: device closed");
		if (publicKey.length !== 32) throw new Error("wireguard: public key must be 32 bytes");
		const id = hex$1(publicKey);
		let peer = this.#peers.get(id);
		if (!peer) {
			const ss = x25519(this.#priv, publicKey);
			if (isZero(ss)) throw new Error("wireguard: invalid peer public key");
			peer = new Peer(this.#clock, publicKey.slice(), ss, this.#handlers);
			this.#peers.set(id, peer);
		}
		if (config.allowedIPs) this.#setAllowedIPs(peer, config.allowedIPs);
		if (config.persistentKeepalive !== void 0) {
			const was = peer.keepaliveInterval;
			peer.keepaliveInterval = Math.max(0, config.persistentKeepalive) * 1e3;
			if (peer.keepaliveInterval === 0) peer.persistentKeepalive.del();
			else if (was === 0) this.#sendKeepalive(peer);
		}
	}
	removePeer(publicKey) {
		const peer = this.#peers.get(hex$1(publicKey));
		if (!peer) return false;
		this.#peers.delete(peer.id);
		peer.stopTimers();
		this.#clearSession(peer);
		this.#routes4 = this.#routes4.filter((r) => r.peer !== peer);
		this.#routes6 = this.#routes6.filter((r) => r.peer !== peer);
		this.#routeCache.clear();
		return true;
	}
	hasPeer(publicKey) {
		return this.#peers.has(hex$1(publicKey));
	}
	peer(publicKey) {
		const p = this.#peers.get(hex$1(publicKey));
		return p && this.#status(p);
	}
	peers() {
		return [...this.#peers.values()].map((p) => this.#status(p));
	}
	initiateHandshake(publicKey) {
		const p = this.#peers.get(hex$1(publicKey));
		if (p && !this.#closed) this.#sendInitiation(p, false);
	}
	sendPacket(ip) {
		if (this.#closed || ip.length < 1) return false;
		const peer = this.#route(ip);
		if (!peer) return false;
		const kp = peer.current;
		if (peer.staged.length === 0 && kp && this.#usable(kp)) {
			this.#encryptAndSend(peer, kp, ip);
			this.#keepKeyFreshSending(peer, kp);
			return true;
		}
		this.#stage(peer, ip.slice());
		this.#sendStaged(peer);
		return true;
	}
	receive(sender, dg) {
		if (this.#closed || dg.length < 4) return;
		const type = dg[0];
		if (dg[1] !== 0 || dg[2] !== 0 || dg[3] !== 0) return;
		if (type === MSG_TRANSPORT && dg.length >= TRANSPORT_MIN) this.#receiveTransport(dg);
		else if (type === MSG_INITIATION && dg.length === INITIATION_SIZE) {
			if (this.#checkMacs(sender, dg)) this.#receiveInitiation(dg);
		} else if (type === MSG_RESPONSE && dg.length === RESPONSE_SIZE) {
			if (this.#checkMacs(sender, dg)) this.#receiveResponse(dg);
		} else if (type === MSG_COOKIE && dg.length === COOKIE_SIZE) this.#receiveCookie(dg);
	}
	close() {
		if (this.#closed) return;
		this.#closed = true;
		for (const p of this.#peers.values()) {
			p.stopTimers();
			this.#clearSession(p);
		}
		this.#peers.clear();
		this.#indices.clear();
		this.#routes4 = [];
		this.#routes6 = [];
		this.#routeCache.clear();
		this.#priv.fill(0);
	}
	#status(p) {
		return {
			publicKey: p.publicKey.slice(),
			allowedIPs: p.allowedIPs.slice(),
			persistentKeepalive: p.keepaliveInterval / 1e3,
			lastHandshake: p.lastHandshake,
			handshakes: p.handshakes,
			hasSession: !!p.current && this.#usable(p.current),
			txBytes: p.txBytes,
			rxBytes: p.rxBytes
		};
	}
	#setAllowedIPs(peer, cidrs) {
		const v4 = [];
		const v6 = [];
		for (const c of cidrs) {
			const p = parseCidr(c);
			if (p.v6) v6.push({
				addr: p.addr,
				bits: p.bits,
				peer
			});
			else {
				const mask = p.bits === 0 ? 0 : 4294967295 << 32 - p.bits >>> 0;
				v4.push({
					net: (bytesToU32BE(p.addr) & mask) >>> 0,
					mask,
					bits: p.bits,
					peer
				});
			}
		}
		const taken4 = (r) => r.peer === peer || v4.some((n) => n.net === r.net && n.bits === r.bits);
		const taken6 = (r) => r.peer === peer || v6.some((n) => n.bits === r.bits && equalBytes(n.addr, r.addr));
		for (const other of this.#peers.values()) {
			if (other === peer) continue;
			const n4 = other.allowed4.filter((r) => !taken4(r));
			const n6 = other.allowed6.filter((r) => !taken6(r));
			if (n4.length !== other.allowed4.length || n6.length !== other.allowed6.length) {
				other.allowed4 = n4;
				other.allowed6 = n6;
				other.allowedIPs = [...n4.map(fmt4), ...n6.map(fmt6)];
			}
		}
		peer.allowed4 = v4;
		peer.allowed6 = v6;
		peer.allowedIPs = [...v4.map(fmt4), ...v6.map(fmt6)];
		this.#routes4 = [...this.#routes4.filter((r) => !taken4(r)), ...v4].sort((a, b) => b.bits - a.bits);
		this.#routes6 = [...this.#routes6.filter((r) => !taken6(r)), ...v6].sort((a, b) => b.bits - a.bits);
		this.#routeCache.clear();
	}
	#route(ip) {
		const v = ip[0] >> 4;
		if (v === 4) {
			if (ip.length < 20) return null;
			const dst = u32BE(ip, 16);
			const cached = this.#routeCache.get(dst);
			if (cached !== void 0) return cached;
			let found = null;
			for (const r of this.#routes4) if ((dst & r.mask) >>> 0 === r.net) {
				found = r.peer;
				break;
			}
			if (this.#routeCache.size >= 4096) this.#routeCache.clear();
			this.#routeCache.set(dst, found);
			return found;
		}
		if (v === 6 && ip.length >= 40) {
			for (const r of this.#routes6) if (prefixMatch(ip, 24, r.addr, r.bits)) return r.peer;
		}
		return null;
	}
	#allowedSource(peer, ip) {
		if (ip[0] >> 4 === 4) {
			const src = u32BE(ip, 12);
			for (const r of this.#routes4) if ((src & r.mask) >>> 0 === r.net) return r.peer === peer;
			return false;
		}
		for (const r of this.#routes6) if (prefixMatch(ip, 8, r.addr, r.bits)) return r.peer === peer;
		return false;
	}
	#newIndex(peer) {
		for (;;) {
			const i = u32$1(randomBytes(4), 0);
			if (i !== 0 && !this.#indices.has(i)) {
				this.#indices.set(i, {
					peer,
					keypair: null
				});
				return i;
			}
		}
	}
	#dropHandshakeIndex(hs) {
		if (hs.localIndex !== 0) {
			const e = this.#indices.get(hs.localIndex);
			if (e && !e.keypair) this.#indices.delete(hs.localIndex);
			hs.localIndex = 0;
		}
	}
	#deleteKeypair(kp) {
		if (!kp) return;
		this.#indices.delete(kp.localIndex);
		kp.send.fill(0);
		kp.recv.fill(0);
	}
	#clearHandshake(hs) {
		this.#dropHandshakeIndex(hs);
		hs.state = HS_NONE;
		hs.ephPriv.fill(0);
		hs.ephPriv = EMPTY;
		hs.chainKey = EMPTY;
		hs.hash = EMPTY;
		hs.remoteEph = EMPTY;
	}
	#clearSession(p) {
		this.#deleteKeypair(p.previous);
		this.#deleteKeypair(p.current);
		this.#deleteKeypair(p.next);
		p.previous = p.current = p.next = null;
		this.#clearHandshake(p.hs);
		p.staged.length = 0;
	}
	#usable(kp) {
		return kp.sendCounter < REJECT_AFTER_MESSAGES && this.#clock.now() - kp.created < 18e4;
	}
	#beginSession(peer, initiator) {
		const hs = peer.hs;
		const [k1, k2] = hkdfBlake2s(hs.chainKey, EMPTY, 2);
		const kp = {
			send: initiator ? k1 : k2,
			recv: initiator ? k2 : k1,
			sendCounter: 0,
			replay: new ReplayFilter(),
			created: this.#clock.now(),
			initiator,
			localIndex: hs.localIndex,
			remoteIndex: hs.remoteIndex
		};
		this.#indices.set(kp.localIndex, {
			peer,
			keypair: kp
		});
		hs.localIndex = 0;
		this.#clearHandshake(hs);
		if (initiator) {
			if (peer.next) {
				this.#deleteKeypair(peer.previous);
				peer.previous = peer.next;
				peer.next = null;
				this.#deleteKeypair(peer.current);
			} else {
				this.#deleteKeypair(peer.previous);
				peer.previous = peer.current;
			}
			peer.current = kp;
		} else {
			this.#deleteKeypair(peer.next);
			peer.next = kp;
			this.#deleteKeypair(peer.previous);
			peer.previous = null;
		}
		peer.sentLastMinuteHandshake = false;
		peer.zeroKeyMaterial.mod(REJECT_AFTER_TIME * 3);
	}
	#timestamp() {
		const ms = this.#clock.now();
		let sec = Math.floor(ms / 1e3);
		let nsec = Math.floor((ms - sec * 1e3) * 1e6);
		nsec -= nsec % 16777216;
		if (sec < this.#lastTsSec || sec === this.#lastTsSec && nsec <= this.#lastTsNsec) {
			sec = this.#lastTsSec;
			nsec = this.#lastTsNsec + 16777216;
			if (nsec >= 1e9) {
				sec++;
				nsec = 0;
			}
		}
		this.#lastTsSec = sec;
		this.#lastTsNsec = nsec;
		const t = /* @__PURE__ */ new Uint8Array(12);
		const s = sec + 10;
		putU32BE(t, 0, 1073741824 + Math.floor(s / 4294967296) >>> 0);
		putU32BE(t, 4, s >>> 0);
		putU32BE(t, 8, nsec);
		return t;
	}
	#addMacs(peer, msg) {
		const mac1Off = msg.length - 32;
		const mac1 = blake2s(msg.subarray(0, mac1Off), 16, peer.mac1Key);
		msg.set(mac1, mac1Off);
		peer.lastMac1 = mac1;
		if (peer.cookie && this.#clock.now() - peer.cookieTime < 12e4) msg.set(blake2s(msg.subarray(0, mac1Off + 16), 16, peer.cookie), mac1Off + 16);
	}
	#currentCookieSecret() {
		const now = this.#clock.now();
		if (now - this.#cookieSecretTime >= 12e4) {
			this.#cookieSecret = randomBytes(32);
			this.#cookieSecretTime = now;
		}
		return this.#cookieSecret;
	}
	#underLoad() {
		if (this.#underLoadFn) return this.#underLoadFn();
		const sec = Math.floor(this.#clock.now() / 1e3);
		if (sec !== this.#loadWindow) {
			this.#loadWindow = sec;
			this.#loadCount = 0;
		}
		return ++this.#loadCount > UNDER_LOAD_PER_SECOND;
	}
	#checkMacs(sender, msg) {
		const mac1Off = msg.length - 32;
		const mac1 = msg.subarray(mac1Off, mac1Off + 16);
		if (!equalBytes(blake2s(msg.subarray(0, mac1Off), 16, this.#mac1Key), mac1)) return false;
		if (!this.#underLoad()) return true;
		const cookie = blake2s(sender ?? EMPTY, 16, this.#currentCookieSecret());
		if (equalBytes(blake2s(msg.subarray(0, mac1Off + 16), 16, cookie), msg.subarray(mac1Off + 16))) return true;
		if (!sender) return false;
		const reply = new Uint8Array(COOKIE_SIZE);
		reply[0] = MSG_COOKIE;
		reply.set(msg.subarray(4, 8), 4);
		const nonce = randomBytes(24);
		reply.set(nonce, 8);
		reply.set(xchacha20poly1305Seal(this.#cookieKey, nonce, cookie, mac1), 32);
		this.#log?.("wireguard: under load, sending cookie reply");
		this.#transmit(sender, reply);
		return false;
	}
	#createInitiation(peer) {
		const hs = peer.hs;
		this.#clearHandshake(hs);
		hs.localIndex = this.#newIndex(peer);
		let h = blake2s([INITIAL_HASH, peer.publicKey]);
		let ck = INITIAL_CHAIN_KEY;
		const ephPriv = randomBytes(32);
		const ephPub = x25519Public(ephPriv);
		ck = hkdfBlake2s(ck, ephPub, 1)[0];
		h = blake2s([h, ephPub]);
		let k;
		[ck, k] = hkdfBlake2s(ck, x25519(ephPriv, peer.publicKey), 2);
		const encStatic = chacha20poly1305Seal(k, ZERO_NONCE, this.publicKey, h);
		h = blake2s([h, encStatic]);
		[ck, k] = hkdfBlake2s(ck, peer.staticShared, 2);
		const encTs = chacha20poly1305Seal(k, ZERO_NONCE, this.#timestamp(), h);
		h = blake2s([h, encTs]);
		const msg = new Uint8Array(INITIATION_SIZE);
		msg[0] = MSG_INITIATION;
		putU32(msg, 4, hs.localIndex);
		msg.set(ephPub, 8);
		msg.set(encStatic, 40);
		msg.set(encTs, 88);
		this.#addMacs(peer, msg);
		hs.state = HS_INIT_CREATED;
		hs.hash = h;
		hs.chainKey = ck;
		hs.ephPriv = ephPriv;
		return msg;
	}
	#receiveInitiation(msg) {
		const e = msg.subarray(8, 40);
		let h = blake2s([this.#initialHash, e]);
		let ck = hkdfBlake2s(INITIAL_CHAIN_KEY, e, 1)[0];
		const es = x25519(this.#priv, e);
		if (isZero(es)) return;
		let k;
		[ck, k] = hkdfBlake2s(ck, es, 2);
		const encStatic = msg.subarray(40, 88);
		const peerPub = chacha20poly1305Open(k, ZERO_NONCE, encStatic, h);
		if (!peerPub) return;
		const peer = this.#peers.get(hex$1(peerPub));
		if (!peer) {
			this.#log?.(`wireguard: initiation from unknown peer ${hex$1(peerPub).slice(0, 16)}`);
			return;
		}
		h = blake2s([h, encStatic]);
		[ck, k] = hkdfBlake2s(ck, peer.staticShared, 2);
		const encTs = msg.subarray(88, 116);
		const ts = chacha20poly1305Open(k, ZERO_NONCE, encTs, h);
		if (!ts) return;
		h = blake2s([h, encTs]);
		const hs = peer.hs;
		const now = this.#clock.now();
		if (compareBytes(ts, hs.lastTimestamp) <= 0) {
			this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: replayed initiation`);
			return;
		}
		if (now - hs.lastInitiationConsumption < HANDSHAKE_INITIATION_RATE) {
			this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: initiation flood`);
			return;
		}
		this.#clearHandshake(hs);
		hs.state = HS_INIT_CONSUMED;
		hs.hash = h;
		hs.chainKey = ck;
		hs.remoteEph = e.slice();
		hs.remoteIndex = u32$1(msg, 4);
		hs.lastTimestamp = ts;
		hs.lastInitiationConsumption = now;
		this.#authenticatedReceived(peer);
		this.#sendResponse(peer);
	}
	#sendResponse(peer) {
		const hs = peer.hs;
		if (hs.state !== HS_INIT_CONSUMED) return;
		this.#dropHandshakeIndex(hs);
		hs.localIndex = this.#newIndex(peer);
		const ephPriv = randomBytes(32);
		const ephPub = x25519Public(ephPriv);
		let h = blake2s([hs.hash, ephPub]);
		let ck = hkdfBlake2s(hs.chainKey, ephPub, 1)[0];
		ck = hkdfBlake2s(ck, x25519(ephPriv, hs.remoteEph), 1)[0];
		ck = hkdfBlake2s(ck, x25519(ephPriv, peer.publicKey), 1)[0];
		const [ck2, tau, k] = hkdfBlake2s(ck, ZERO32, 3);
		h = blake2s([h, tau]);
		const empty = chacha20poly1305Seal(k, ZERO_NONCE, EMPTY, h);
		h = blake2s([h, empty]);
		ephPriv.fill(0);
		const msg = new Uint8Array(RESPONSE_SIZE);
		msg[0] = MSG_RESPONSE;
		putU32(msg, 4, hs.localIndex);
		putU32(msg, 8, hs.remoteIndex);
		msg.set(ephPub, 12);
		msg.set(empty, 44);
		this.#addMacs(peer, msg);
		hs.state = HS_RESP_CREATED;
		hs.hash = h;
		hs.chainKey = ck2;
		hs.lastSentHandshake = this.#clock.now();
		this.#beginSession(peer, false);
		this.#authenticatedSent(peer);
		this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: sending handshake response`);
		this.#transmit(peer.publicKey, msg);
	}
	#receiveResponse(msg) {
		const idx = u32$1(msg, 8);
		const entry = this.#indices.get(idx);
		if (!entry || entry.keypair) return;
		const peer = entry.peer;
		const hs = peer.hs;
		if (hs.state !== HS_INIT_CREATED || hs.localIndex !== idx) return;
		const e = msg.subarray(12, 44);
		let h = blake2s([hs.hash, e]);
		let ck = hkdfBlake2s(hs.chainKey, e, 1)[0];
		const ee = x25519(hs.ephPriv, e);
		if (isZero(ee)) return;
		ck = hkdfBlake2s(ck, ee, 1)[0];
		ck = hkdfBlake2s(ck, x25519(this.#priv, e), 1)[0];
		const [ck2, tau, k] = hkdfBlake2s(ck, ZERO32, 3);
		h = blake2s([h, tau]);
		const empty = msg.subarray(44, 60);
		if (!chacha20poly1305Open(k, ZERO_NONCE, empty, h)) return;
		h = blake2s([h, empty]);
		hs.state = HS_RESP_CONSUMED;
		hs.hash = h;
		hs.chainKey = ck2;
		hs.remoteIndex = u32$1(msg, 4);
		this.#authenticatedReceived(peer);
		this.#beginSession(peer, true);
		this.#handshakeComplete(peer);
		this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: handshake complete (initiator)`);
		this.#sendKeepalive(peer);
	}
	#receiveCookie(msg) {
		const entry = this.#indices.get(u32$1(msg, 4));
		if (!entry) return;
		const peer = entry.peer;
		if (!peer.lastMac1) return;
		const cookie = xchacha20poly1305Open(peer.cookieKey, msg.subarray(8, 32), msg.subarray(32, 64), peer.lastMac1);
		if (!cookie) return;
		peer.cookie = cookie;
		peer.cookieTime = this.#clock.now();
		peer.lastMac1 = null;
		this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: got cookie`);
	}
	#sendInitiation(peer, isRetry) {
		if (!isRetry) peer.attempts = 0;
		const now = this.#clock.now();
		if (now - peer.hs.lastSentHandshake < 5e3) return;
		peer.hs.lastSentHandshake = now;
		const msg = this.#createInitiation(peer);
		this.#authenticatedSent(peer);
		peer.retransmitHandshake.mod(REKEY_TIMEOUT + Math.floor(Math.random() * REKEY_TIMEOUT_JITTER_MAX));
		this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: sending handshake initiation${isRetry ? ` (retry ${peer.attempts})` : ""}`);
		this.#transmit(peer.publicKey, msg);
	}
	#receiveTransport(dg) {
		const entry = this.#indices.get(u32$1(dg, 4));
		const kp = entry?.keypair;
		if (!entry || !kp) return;
		const peer = entry.peer;
		if (this.#clock.now() - kp.created >= 18e4) return;
		const lo = u32$1(dg, 8);
		const hi = u32$1(dg, 12);
		if (hi >= 2097152) return;
		const counter = hi * 4294967296 + lo;
		const nonce = this.#nonce;
		nonce.set(dg.subarray(8, 16), 4);
		const pt = chacha20poly1305Open(kp.recv, nonce, dg.subarray(TRANSPORT_HEADER));
		if (!pt || !kp.replay.check(counter)) return;
		if (kp === peer.next) {
			this.#deleteKeypair(peer.previous);
			peer.previous = peer.current;
			peer.current = kp;
			peer.next = null;
			this.#handshakeComplete(peer);
			this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: handshake complete (responder)`);
			if (peer.staged.length) this.#sendStaged(peer);
		}
		this.#keepKeyFreshReceiving(peer);
		this.#authenticatedReceived(peer);
		peer.rxBytes += dg.length;
		if (pt.length === 0) return;
		const len = ipLength(pt);
		if (len === 0 || len > pt.length) return;
		const ip = len === pt.length ? pt : pt.subarray(0, len);
		if (!this.#allowedSource(peer, ip)) return;
		if (!peer.sendKeepalive.pending) peer.sendKeepalive.mod(KEEPALIVE_TIMEOUT);
		else peer.needAnotherKeepalive = true;
		try {
			this.#onPacket(peer.publicKey, ip);
		} catch (err) {
			this.#log?.(`wireguard: onPacket threw: ${String(err)}`);
		}
	}
	#stage(peer, pkt) {
		if (peer.staged.length >= MAX_STAGED) peer.staged.shift();
		peer.staged.push(pkt);
	}
	#sendStaged(peer) {
		const kp = peer.current;
		if (!kp || !this.#usable(kp)) {
			this.#sendInitiation(peer, false);
			return;
		}
		const staged = peer.staged;
		peer.staged = [];
		for (const pkt of staged) this.#encryptAndSend(peer, kp, pkt);
		this.#keepKeyFreshSending(peer, kp);
	}
	#encryptAndSend(peer, kp, pt) {
		const counter = kp.sendCounter++;
		const len = pt.length;
		let padded = len + 15 & -16;
		if (padded > this.#mtu) padded = Math.max(len, this.#mtu);
		let input = pt;
		if (padded !== len) {
			if (this.#pad.length < padded) this.#pad = new Uint8Array(padded * 2);
			input = this.#pad.subarray(0, padded);
			input.set(pt);
			input.fill(0, len);
		}
		const nonce = this.#nonce;
		const lo = counter >>> 0;
		const hi = Math.floor(counter / 4294967296);
		nonce[0] = nonce[1] = nonce[2] = nonce[3] = 0;
		putU32(nonce, 4, lo);
		putU32(nonce, 8, hi);
		const ct = chacha20poly1305Seal(kp.send, nonce, input);
		const out = new Uint8Array(TRANSPORT_HEADER + ct.length);
		out[0] = MSG_TRANSPORT;
		putU32(out, 4, kp.remoteIndex);
		putU32(out, 8, lo);
		putU32(out, 12, hi);
		out.set(ct, TRANSPORT_HEADER);
		this.#authenticatedSent(peer);
		if (len > 0 && !peer.newHandshake.pending) peer.newHandshake.mod(15e3 + Math.floor(Math.random() * REKEY_TIMEOUT_JITTER_MAX));
		peer.txBytes += out.length;
		this.#transmit(peer.publicKey, out);
	}
	#sendKeepalive(peer) {
		if (peer.staged.length === 0) peer.staged.push(EMPTY);
		this.#sendStaged(peer);
	}
	#keepKeyFreshSending(peer, kp) {
		if (kp.sendCounter > REKEY_AFTER_MESSAGES || kp.initiator && this.#clock.now() - kp.created > 12e4) this.#sendInitiation(peer, false);
	}
	#keepKeyFreshReceiving(peer) {
		if (peer.sentLastMinuteHandshake) return;
		const kp = peer.current;
		if (kp && kp.initiator && this.#clock.now() - kp.created > 165e3) {
			peer.sentLastMinuteHandshake = true;
			this.#sendInitiation(peer, false);
		}
	}
	#transmit(to, dg) {
		try {
			this.#send(to, dg);
		} catch (err) {
			this.#log?.(`wireguard: send threw: ${String(err)}`);
		}
	}
	#authenticatedSent(peer) {
		peer.sendKeepalive.del();
		if (peer.keepaliveInterval > 0) peer.persistentKeepalive.mod(peer.keepaliveInterval);
	}
	#authenticatedReceived(peer) {
		peer.newHandshake.del();
		if (peer.keepaliveInterval > 0) peer.persistentKeepalive.mod(peer.keepaliveInterval);
	}
	#handshakeComplete(peer) {
		peer.retransmitHandshake.del();
		peer.attempts = 0;
		peer.lastHandshake = this.#clock.now();
		peer.handshakes++;
	}
	#onRetransmit(peer) {
		if (this.#closed) return;
		if (peer.attempts > MAX_TIMER_HANDSHAKES) {
			this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: handshake did not complete after ${peer.attempts + 2} attempts, giving up`);
			peer.sendKeepalive.del();
			peer.staged.length = 0;
			if (!peer.zeroKeyMaterial.pending) peer.zeroKeyMaterial.mod(REJECT_AFTER_TIME * 3);
			return;
		}
		peer.attempts++;
		this.#sendInitiation(peer, true);
	}
	#onSendKeepalive(peer) {
		if (this.#closed) return;
		this.#sendKeepalive(peer);
		if (peer.needAnotherKeepalive) {
			peer.needAnotherKeepalive = false;
			peer.sendKeepalive.mod(KEEPALIVE_TIMEOUT);
		}
	}
	#onNewHandshake(peer) {
		if (this.#closed) return;
		this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: no reply to data, retrying handshake`);
		this.#sendInitiation(peer, false);
	}
	#onZeroKeyMaterial(peer) {
		if (this.#closed) return;
		this.#log?.(`wireguard: ${peer.id.slice(0, 16)}: zeroing key material`);
		this.#clearSession(peer);
	}
	#onPersistentKeepalive(peer) {
		if (this.#closed || peer.keepaliveInterval === 0) return;
		this.#sendKeepalive(peer);
	}
};
function u32$1(b, o) {
	return (b[o] | b[o + 1] << 8 | b[o + 2] << 16 | b[o + 3] << 24) >>> 0;
}
function putU32(b, o, v) {
	b[o] = v & 255;
	b[o + 1] = v >>> 8 & 255;
	b[o + 2] = v >>> 16 & 255;
	b[o + 3] = v >>> 24 & 255;
}
function u32BE(b, o) {
	return (b[o] << 24 | b[o + 1] << 16 | b[o + 2] << 8 | b[o + 3]) >>> 0;
}
function putU32BE(b, o, v) {
	b[o] = v >>> 24 & 255;
	b[o + 1] = v >>> 16 & 255;
	b[o + 2] = v >>> 8 & 255;
	b[o + 3] = v & 255;
}
function bytesToU32BE(b) {
	return u32BE(b, 0);
}
function isZero(b) {
	let acc = 0;
	for (let i = 0; i < b.length; i++) acc |= b[i];
	return acc === 0;
}
function compareBytes(a, b) {
	for (let i = 0; i < a.length && i < b.length; i++) if (a[i] !== b[i]) return a[i] - b[i];
	return a.length - b.length;
}
const HEX$1 = Array.from({ length: 256 }, (_, i) => i.toString(16).padStart(2, "0"));
function hex$1(b) {
	let s = "";
	for (let i = 0; i < b.length; i++) s += HEX$1[b[i]];
	return s;
}
function ipLength(buf) {
	const v = buf[0] >> 4;
	if (v === 4) return buf.length >= 20 ? buf[2] << 8 | buf[3] : 0;
	if (v === 6) return buf.length >= 40 ? (buf[4] << 8 | buf[5]) + 40 : 0;
	return 0;
}
function prefixMatch(ip, off, addr, bits) {
	const full = bits >> 3;
	for (let i = 0; i < full; i++) if (ip[off + i] !== addr[i]) return false;
	const rem = bits & 7;
	if (rem === 0) return true;
	const mask = 255 << 8 - rem & 255;
	return (ip[off + full] & mask) === (addr[full] & mask);
}
function parseCidr(s) {
	const slash = s.indexOf("/");
	const a = slash < 0 ? s : s.slice(0, slash);
	const addr = a.includes(":") ? parseIPv6(a) : parseIPv4(a);
	if (!addr) throw new Error(`wireguard: bad address ${s}`);
	const max = addr.length * 8;
	const bits = slash < 0 ? max : Number(s.slice(slash + 1));
	if (!Number.isInteger(bits) || bits < 0 || bits > max) throw new Error(`wireguard: bad prefix ${s}`);
	for (let i = 0; i < addr.length; i++) {
		const keep = Math.max(0, Math.min(8, bits - i * 8));
		addr[i] = addr[i] & 255 << 8 - keep & 255;
	}
	return {
		v6: addr.length === 16,
		addr,
		bits
	};
}
function parseIPv4(s) {
	const parts = s.split(".");
	if (parts.length !== 4) return null;
	const out = /* @__PURE__ */ new Uint8Array(4);
	for (let i = 0; i < 4; i++) {
		const p = parts[i];
		if (!/^\d{1,3}$/.test(p) || Number(p) > 255) return null;
		out[i] = Number(p);
	}
	return out;
}
function parseIPv6(s) {
	const dbl = s.indexOf("::");
	if (dbl !== s.lastIndexOf("::")) return null;
	const words = (part) => {
		if (part === "") return [];
		const out = [];
		for (const w of part.split(":")) if (w.includes(".")) {
			const v4 = parseIPv4(w);
			if (!v4) return null;
			out.push(v4[0] << 8 | v4[1], v4[2] << 8 | v4[3]);
		} else if (/^[0-9a-fA-F]{1,4}$/.test(w)) out.push(parseInt(w, 16));
		else return null;
		return out;
	};
	let all;
	if (dbl < 0) {
		const w = words(s);
		if (!w || w.length !== 8) return null;
		all = w;
	} else {
		const head = words(s.slice(0, dbl));
		const tail = words(s.slice(dbl + 2));
		if (!head || !tail || head.length + tail.length > 7) return null;
		all = [
			...head,
			...new Array(8 - head.length - tail.length).fill(0),
			...tail
		];
	}
	const out = /* @__PURE__ */ new Uint8Array(16);
	for (let i = 0; i < 8; i++) {
		out[i * 2] = all[i] >> 8;
		out[i * 2 + 1] = all[i] & 255;
	}
	return out;
}
function fmt4(r) {
	return `${r.net >>> 24}.${r.net >>> 16 & 255}.${r.net >>> 8 & 255}.${r.net & 255}/${r.bits}`;
}
function fmt6(r) {
	const w = [];
	for (let i = 0; i < 16; i += 2) w.push((r.addr[i] << 8 | r.addr[i + 1]).toString(16));
	return `${w.join(":")}/${r.bits}`;
}
const DEFAULT_RESERVED = [
	"0.0.0.0/8",
	"127.0.0.0/8",
	"224.0.0.0/3",
	"169.254.0.0/16",
	"100.100.100.100/32",
	"10.0.2.0/24",
	"198.18.0.0/15",
	"198.51.100.0/24"
];
const isDefaultRoute = (p) => p === "0.0.0.0/0" || p === "::/0" || prefixKey(p)?.endsWith("/0") === true;
const DEFAULT4 = "4:00000000/0";
const offersExit = (n) => n.AllowedIPs.some((p) => prefixKey(p) === DEFAULT4);
function findExitNode(nodes, choice) {
	const c = choice.trim().toLowerCase().replace(/\.$/, "");
	if (!c) return void 0;
	const rank = (n) => {
		if (n.Addresses.some((a) => a.replace(/\/\d+$/, "").toLowerCase() === c)) return 0;
		const name = (n.Name ?? "").toLowerCase().replace(/\.$/, "");
		if (name && name === c) return 1;
		if (name && name.split(".")[0] === c || (n.ComputedName ?? "").toLowerCase() === c) return 2;
		if ((n.Hostinfo?.Hostname ?? "").toLowerCase() === c) return 3;
		return 4;
	};
	let best, bestRank = 4;
	for (const n of nodes) {
		const r = rank(n);
		if (r > bestRank || r === 4) continue;
		if (best && r === bestRank && (offersExit(best) !== offersExit(n) ? offersExit(best) : best.ID < n.ID)) continue;
		best = n;
		bestRank = r;
	}
	return best;
}
function prefixKey(p) {
	try {
		const c = parseCidr(p);
		return `${c.v6 ? 6 : 4}:${hex(c.addr)}/${c.bits}`;
	} catch {
		return null;
	}
}
var PeerTable = class {
	peers = /* @__PURE__ */ new Map();
	routes = [];
	exitNode = null;
	#acceptRoutes;
	#reserved;
	#cache = /* @__PURE__ */ new Map();
	constructor(opts = {}) {
		this.#acceptRoutes = opts.acceptRoutes ?? false;
		this.#reserved = (opts.reserved ?? DEFAULT_RESERVED).map((r) => parseRange4(r)).filter((r) => !!r);
	}
	reserved(ip) {
		return this.#reserved.some((r) => ip >= r.lo && ip <= r.hi);
	}
	sync(nodes, wg, log = () => {}) {
		const next = /* @__PURE__ */ new Map();
		const owner = /* @__PURE__ */ new Map();
		const wanted = /* @__PURE__ */ new Map();
		for (const node of [...nodes].sort((a, b) => a.ID - b.ID)) {
			if (!node.Key || node.Expired) continue;
			let key, disco = null;
			try {
				key = keyFromText(node.Key, "nodekey");
				if (node.DiscoKey) disco = keyFromText(node.DiscoKey, "discokey");
			} catch {
				continue;
			}
			const id = hex(key);
			if (next.has(id)) continue;
			const old = this.peers.get(id);
			next.set(id, {
				node,
				key,
				disco,
				allowed: old?.allowed ?? [],
				pongs: old?.pongs ?? 0,
				pongWindow: old?.pongWindow ?? 0
			});
			const own = new Set(node.Addresses);
			const list = [];
			for (const p of this.#acceptRoutes ? [...node.Addresses, ...node.AllowedIPs] : node.Addresses) {
				if (isDefaultRoute(p)) continue;
				if (!this.#acceptRoutes && !own.has(p)) continue;
				const k = prefixKey(p);
				if (!k || owner.has(k)) continue;
				owner.set(k, id);
				list.push(p);
			}
			if (node.ID === this.exitNode && offersExit(node) && !owner.has(DEFAULT4)) {
				owner.set(DEFAULT4, id);
				list.push("0.0.0.0/0");
			}
			wanted.set(id, list);
		}
		for (const [id, old] of this.peers) if (!next.has(id)) wg.removePeer(old.key);
		for (const [id, p] of next) {
			const list = wanted.get(id);
			if (!!this.peers.has(id) && p.allowed.join() === list.join()) continue;
			try {
				wg.setPeer(p.key, { allowedIPs: list });
				p.allowed = list;
			} catch (e) {
				log(`[tailscale] peer ${p.node.Name ?? p.node.ID}: ${e?.message ?? e}`);
				next.delete(id);
			}
		}
		this.peers = next;
		const routes = [];
		for (const p of next.values()) for (const pre of p.allowed) {
			if (pre.includes(":")) continue;
			const r = parseRange4(pre);
			if (!r || this.#reserved.some((x) => r.lo >= x.lo && r.hi <= x.hi)) continue;
			routes.push({
				...r,
				bits: prefixBits(pre),
				peer: p
			});
		}
		this.routes = routes.sort((a, b) => b.bits - a.bits);
		this.#cache.clear();
	}
	lookup(dst) {
		const hit = this.#cache.get(dst);
		if (hit !== void 0) return hit;
		let found = null;
		if (!this.reserved(dst)) {
			for (const r of this.routes) if (dst >= r.lo && dst <= r.hi) {
				found = r;
				break;
			}
		}
		if (this.#cache.size >= 4096) this.#cache.clear();
		this.#cache.set(dst, found);
		return found;
	}
	clear() {
		this.peers.clear();
		this.routes = [];
		this.#cache.clear();
	}
};
function prefixBits(p) {
	const i = p.indexOf("/");
	return i < 0 ? 32 : Number(p.slice(i + 1));
}
const HEX = Array.from({ length: 256 }, (_, i) => i.toString(16).padStart(2, "0"));
function hex(b) {
	let s = "";
	for (let i = 0; i < b.length; i++) s += HEX[b[i]];
	return s;
}
const GUEST_INTERFACE = "tailscale0";
const GATEWAY = "10.0.2.2";
const SCRIPT_TIMEOUT_MS = 45e3;
const same = (a, b) => a === b || !!a && !!b && a.ipv4 === b.ipv4 && a.routes.join() === b.routes.join();
const ipv4Re = /^\d{1,3}(\.\d{1,3}){3}$/;
const prefixRe = /^\d{1,3}(\.\d{1,3}){3}\/\d{1,2}$/;
function configureScript(w) {
	if (!ipv4Re.test(w.ipv4) || !w.routes.every((r) => prefixRe.test(r))) throw new Error(`bad address or route: ${w.ipv4} ${w.routes.join(" ")}`);
	const dev = GUEST_INTERFACE;
	return [
		`ip link show ${dev} >/dev/null 2>&1 || ip link add ${dev} type dummy || exit 3`,
		`ip link set ${dev} up || exit 4`,
		`ip -4 addr flush dev ${dev}`,
		`ip addr add ${w.ipv4}/32 dev ${dev} || exit 5`,
		...w.routes.map((r) => `ip route replace ${r} via ${GATEWAY} src ${w.ipv4} || exit 6`),
		`ip -4 addr show dev ${dev} | grep -q "inet ${w.ipv4}/32" || exit 7`
	].join("\n");
}
function removeScript() {
	return `ip link show ${GUEST_INTERFACE} >/dev/null 2>&1 || exit 0\nip link del ${GUEST_INTERFACE}`;
}
var GuestAddress = class {
	#exec;
	#log;
	#onChange;
	#want = null;
	#have = null;
	#dirty = false;
	#running = null;
	#error;
	#closed = false;
	#abort = new AbortController();
	constructor(o) {
		this.#exec = o.exec;
		this.#log = o.log;
		this.#onChange = o.onChange;
	}
	get address() {
		return this.#have?.ipv4 ?? "";
	}
	status() {
		const s = {
			mode: this.#have ? "address" : "rewrite",
			enabled: true,
			busy: !!this.#running
		};
		if (this.#have) Object.assign(s, {
			interface: GUEST_INTERFACE,
			address: this.#have.ipv4,
			routes: [...this.#have.routes]
		});
		if (this.#error) s.error = this.#error;
		return s;
	}
	set(want) {
		if (this.#closed || same(want, this.#want)) return;
		this.#want = want;
		this.#kick();
	}
	reset() {
		if (this.#closed || !this.#have) return;
		this.#log("[tailscale] guest: its network was reset; configuring its address again");
		this.#have = null;
		this.#onChange();
		this.#kick();
	}
	async close() {
		if (this.#closed) return;
		this.#want = null;
		this.#kick();
		await this.#running?.catch(() => {});
		this.#closed = true;
		this.#abort.abort();
	}
	#kick() {
		this.#dirty = true;
		this.#running ??= this.#loop().finally(() => {
			this.#running = null;
			this.#onChange();
		});
	}
	async #loop() {
		while (this.#dirty && !this.#closed) {
			this.#dirty = false;
			const want = this.#want;
			if (want && same(want, this.#have)) continue;
			const had = this.#have;
			if (had) {
				this.#have = null;
				this.#onChange();
			}
			if (!want && !had && this.#error === void 0 && !this.#tried) continue;
			this.#tried = true;
			const script = want ? configureScript(want) : removeScript();
			try {
				const r = await this.#run(script);
				if (r.exitCode !== 0) throw new Error(`exit ${r.exitCode}${r.stderr.trim() ? `: ${r.stderr.trim().split("\n").at(-1)}` : ""}`);
				this.#error = void 0;
				if (want) {
					this.#have = want;
					this.#log(`[tailscale] guest: ${want.ipv4} on ${GUEST_INTERFACE}, routes ${want.routes.join(", ")}`);
				} else this.#log(`[tailscale] guest: ${GUEST_INTERFACE} removed`);
			} catch (e) {
				this.#error = `${want ? "configuring" : "removing"} the guest's address: ${e?.message ?? e}`;
				this.#log(`[tailscale] ${this.#error} (NetStack keeps rewriting 10.0.2.15)`);
			}
			this.#onChange();
		}
	}
	#tried = false;
	#run(script) {
		const ctl = new AbortController();
		const timer = setTimeout(() => ctl.abort(/* @__PURE__ */ new Error(`no answer in ${SCRIPT_TIMEOUT_MS / 1e3} s`)), SCRIPT_TIMEOUT_MS);
		const onClose = () => ctl.abort(/* @__PURE__ */ new Error("closed"));
		this.#abort.signal.addEventListener("abort", onClose, { once: true });
		return this.#exec(script, ctl.signal).finally(() => {
			clearTimeout(timer);
			this.#abort.signal.removeEventListener("abort", onClose);
		});
	}
};
const TAILSCALE_MTU = 1280;
const TAILNET_RANGE = "100.64.0.0/10";
const QUEUE_PER_REGION = 64;
const REGION_IDLE_MS = 6e4;
const PROBE_TIMEOUT_MS = 4e3;
const PROBE_GRACE_MS = 250;
const HOME_ECHO_MS = 1500;
const PROTO_ICMP = 1;
const PROTO_TSMP = 99;
const PONGS_PER_SECOND = 8;
const TS_NET = "ts.net";
const EXIT_FALLBACK_RESOLVERS = ["1.1.1.1", "8.8.8.8"];
function tailscaleFromSpec(spec, o) {
	const emit = (e) => {
		try {
			o.onEvent?.(e);
		} catch {}
	};
	const client = new TailscaleClient({
		...spec,
		hostname: spec.hostname ?? "unkernel",
		log: o.log,
		onState: (state) => emit({
			type: "state",
			state
		}),
		onAuthURL: (url) => emit({
			type: "authurl",
			url
		}),
		onStatus: (status) => emit({
			type: "status",
			status
		})
	});
	client.start();
	return client;
}
function defaultDerpURL(node, controlURL) {
	const cu = new URL(controlURL);
	const plain = cu.protocol === "http:" && (node.HostName === cu.hostname || node.IPv4 === cu.hostname);
	const host = node.HostName.includes(":") ? `[${node.HostName}]` : node.HostName;
	const port = node.DERPPort && node.DERPPort !== (plain ? 80 : 443) ? `:${node.DERPPort}` : "";
	return `${plain ? "ws" : "wss"}://${host}${port}/derp`;
}
var TailscaleClient = class {
	controlURL;
	onPacket;
	mtu = TAILSCALE_MTU;
	#opts;
	#log;
	#control;
	#filter = new PacketFilter();
	#listeners = /* @__PURE__ */ new Set();
	#wg = null;
	#wgKey = "";
	#nodePriv = null;
	#disco = null;
	#regions = /* @__PURE__ */ new Map();
	#derpMap = null;
	#home = 0;
	#choosing = null;
	#reported = 0;
	#retry;
	#table;
	#claims = [parseRange4(TAILNET_RANGE)];
	#names = /* @__PURE__ */ new Map();
	#suffixes = [TS_NET];
	#netmap = null;
	#ipv4 = 0;
	#addresses = [];
	#state = "idle";
	#authURL;
	#error;
	#sweep = null;
	#statusQueued = false;
	#closed = false;
	#offs = [];
	#guest = null;
	#exitChoice = null;
	stats = {
		txPackets: 0,
		txBytes: 0,
		rxPackets: 0,
		rxBytes: 0,
		filtered: 0,
		noRoute: 0,
		ipv6Dropped: 0,
		derpDropped: 0,
		discoPongs: 0,
		tsmpPongs: 0,
		echoReplies: 0
	};
	constructor(opts) {
		this.#opts = opts;
		this.#log = opts.log ?? (() => {});
		this.onPacket = opts.onPacket ?? null;
		this.#table = new PeerTable({
			acceptRoutes: opts.acceptRoutes,
			reserved: opts.reserved ?? DEFAULT_RESERVED
		});
		this.#exitChoice = opts.exitNode?.trim() || null;
		this.controlURL = (opts.controlURL ?? "https://controlplane.tailscale.com").replace(/\/+$/, "");
		this.#control = new ControlClient({
			controlURL: this.controlURL,
			hostname: opts.hostname,
			authKey: opts.authKey,
			state: opts.state,
			ephemeral: opts.ephemeral,
			tags: opts.tags,
			controlPublicKey: opts.controlPublicKey,
			WebSocket: opts.WebSocket,
			fetch: opts.fetch,
			logger: (m) => this.#log(`[tailscale] ${m}`),
			hostinfo: {
				Userspace: true,
				UserspaceRouter: true,
				App: "unkernel"
			},
			onMapResponse: opts.onMapResponse
		});
		const c = this.#control;
		this.#offs.push(c.on("state", (s) => {
			try {
				opts.onState?.(s);
			} catch {}
		}), c.on("authurl", (url) => {
			this.#authURL = url;
			this.#log(`[tailscale] log in at ${url}`);
			try {
				opts.onAuthURL?.(url);
			} catch {}
			this.#changed();
		}), c.on("status", () => this.#changed()), c.on("error", (e) => {
			this.#error = e.message;
			this.#changed();
		}), c.on("netmap", (nm) => this.#onNetMap(nm)));
	}
	get state() {
		return this.#control.state;
	}
	get netmap() {
		return this.#netmap;
	}
	get addresses() {
		return [...this.#addresses];
	}
	get ipv4() {
		return this.#ipv4;
	}
	start() {
		if (this.#closed || this.#state !== "idle") return;
		this.#setState("starting");
		this.#control.start();
		this.#sweep = setInterval(() => this.#sweepRegions(), REGION_IDLE_MS / 4);
		this.#sweep.unref?.();
	}
	ready(timeoutMs = 0) {
		if (this.#state === "running") return Promise.resolve();
		return new Promise((resolve, reject) => {
			let timer;
			const off = this.on("status", (s) => {
				if (s.state === "running") {
					done();
					resolve();
				} else if (s.state === "stopped" || s.state === "logged-out") {
					done();
					reject(/* @__PURE__ */ new Error(`tailscale: ${s.state}`));
				}
			});
			const done = () => {
				off();
				clearTimeout(timer);
			};
			if (timeoutMs > 0) timer = setTimeout(() => {
				done();
				reject(/* @__PURE__ */ new Error(`tailscale: not running after ${timeoutMs} ms (${this.#state}${this.#error ? `: ${this.#error}` : ""})`));
			}, timeoutMs);
		});
	}
	on(event, fn) {
		this.#listeners.add(fn);
		return () => void this.#listeners.delete(fn);
	}
	sendPacket(ip) {
		const wg = this.#wg;
		if (!wg || ip.length < 20 || ip[0] >> 4 !== 4 || !this.#ipv4 || u32(ip, 12) !== this.#ipv4 || !this.#lookup(u32(ip, 16))) {
			this.stats.noRoute++;
			return false;
		}
		this.#filter.noteOutbound(ip);
		this.stats.txPackets++;
		this.stats.txBytes += ip.length;
		return wg.sendPacket(ip);
	}
	routesIPv4(dst) {
		if (this.#table.reserved(dst)) return false;
		return this.#exiting() || this.#claims.some((r) => dst >= r.lo && dst <= r.hi) || this.#lookup(dst) !== null;
	}
	setExitNode(choice) {
		const c = choice?.trim() || null;
		if (c === this.#exitChoice) return;
		this.#exitChoice = c;
		this.#log(`[tailscale] exit node: ${c ?? "none"}`);
		if (this.#netmap && this.#wg && !this.#closed) this.#syncPeers(this.#netmap);
		this.#updateGuest();
		this.#changed();
	}
	get exitNode() {
		return this.#exitChoice;
	}
	get exitDNS() {
		if (!this.#exiting()) return null;
		if (!this.#exitUsable()) return [];
		const own = [];
		for (const r of this.#netmap?.dns?.Resolvers ?? []) {
			const m = /^(\d{1,3}(?:\.\d{1,3}){3})(?::(\d{1,5}))?$/.exec(r.Addr ?? "");
			const ip = m ? parseIp4(m[1]) : null;
			const port = m?.[2] ? Number(m[2]) : 53;
			if (ip !== null && port > 0 && port < 65536 && !this.#table.reserved(ip) && !own.some((x) => x.ip === ip && x.port === port)) own.push({
				ip,
				port
			});
		}
		return own.length ? own : EXIT_FALLBACK_RESOLVERS.map((a) => ({
			ip: parseIp4(a),
			port: 53
		}));
	}
	#exiting() {
		return this.#exitChoice !== null && !this.#closed;
	}
	#exitUsable() {
		return this.#exiting() && !!this.#wg && this.#table.routes.some((r) => r.bits === 0);
	}
	#exitPeer(nm) {
		if (this.#exitChoice === null) return { id: null };
		if (!nm || this.#closed) return {
			id: null,
			reason: "not connected"
		};
		const node = findExitNode(nm.peers, this.#exitChoice);
		const reason = !node ? "not found" : !offersExit(node) ? "not an exit node" : node.Expired ? "expired" : node.Online === false ? "offline" : void 0;
		return {
			node,
			id: node && !reason ? node.ID : null,
			reason
		};
	}
	route(dst) {
		const n = parseIp4(dst);
		const r = n === null ? null : this.#lookupRoute(n);
		return r ? {
			prefix: fmtRange(r),
			peer: nodeName(r.peer.node),
			nodeKey: r.peer.node.Key
		} : void 0;
	}
	routeTable() {
		return this.#table.routes.map((r) => ({
			prefix: fmtRange(r),
			peer: nodeName(r.peer.node),
			nodeKey: r.peer.node.Key
		}));
	}
	resolve(name) {
		const r = resolveTunnelName(this.#names, this.#suffixes, !!this.#netmap && !this.#closed, name);
		return r ? [...r] : r;
	}
	attachGuest(exec) {
		if (this.#closed || this.#guest) return;
		this.#guest = new GuestAddress({
			exec,
			log: this.#log,
			onChange: () => this.#changed()
		});
		this.#updateGuest();
	}
	get guestAddress() {
		const a = this.#guest?.address;
		const n = a ? parseIp4(a) ?? 0 : 0;
		return n === this.#ipv4 ? n : 0;
	}
	guestReset() {
		this.#guest?.reset();
	}
	#updateGuest() {
		const g = this.#guest;
		if (!g) return;
		const routes = this.tunnelConfig().claims.flatMap((r) => r === "0.0.0.0/0" ? ["0.0.0.0/1", "128.0.0.0/1"] : [r]);
		g.set(this.#ipv4 && !this.#closed ? {
			ipv4: ip4str(this.#ipv4),
			routes
		} : null);
	}
	tunnelConfig() {
		const names = {};
		for (const [k, v] of this.#names) {
			const v4 = v.filter((a) => !a.includes(":"));
			if (v4.length) names[k] = v4;
		}
		const routes = this.#table.routes;
		return {
			ipv4: this.#ipv4 ? ip4str(this.#ipv4) : "",
			claims: [
				TAILNET_RANGE,
				...routes.filter((r) => r.bits > 0 && !this.#claims.some((c) => r.lo >= c.lo && r.hi <= c.hi)).map(fmtRange),
				...this.#exiting() ? ["0.0.0.0/0"] : []
			],
			routes: routes.map(fmtRange),
			names,
			suffixes: [...this.#suffixes],
			known: !!this.#netmap && !this.#closed,
			guest: this.guestAddress ? ip4str(this.guestAddress) : "",
			mtu: TAILSCALE_MTU,
			exitDNS: this.exitDNS
		};
	}
	status() {
		const wgPeers = new Map((this.#wg?.peers() ?? []).map((p) => [hex(p.publicKey), p]));
		const s = {
			state: this.#state,
			control: this.#control.status,
			name: this.#closed ? "" : this.#netmap?.name ?? "",
			addresses: this.addresses,
			homeDERP: this.#home,
			derp: [...this.#regions.values()].map((r) => ({
				region: r.id,
				state: r.client.state,
				home: r.id === this.#home,
				...r.rtt !== void 0 ? { rttMs: r.rtt } : {}
			})),
			peers: [...this.#table.peers.entries()].map(([id, p]) => {
				const w = wgPeers.get(id);
				return {
					id: p.node.ID,
					name: nodeName(p.node),
					addresses: p.node.Addresses.map(stripLen),
					online: p.node.Online ?? null,
					homeDERP: p.node.HomeDERP,
					lastHandshake: w?.lastHandshake ?? 0,
					txBytes: w?.txBytes ?? 0,
					rxBytes: w?.rxBytes ?? 0,
					routes: p.node.AllowedIPs.filter((a) => !p.node.Addresses.includes(a)),
					exitNode: offersExit(p.node)
				};
			}),
			stats: {
				...this.stats,
				filtered: this.stats.filtered + this.#filter.stats.dropped
			},
			guest: this.#guest?.status() ?? {
				mode: "rewrite",
				enabled: false,
				busy: false
			},
			exitNodes: this.#closed ? [] : (this.#netmap?.peers ?? []).filter((n) => offersExit(n) && !n.Expired).map(exitNodeStatus).sort((a, b) => a.name < b.name ? -1 : a.name > b.name ? 1 : a.id - b.id),
			exitNode: null
		};
		if (this.#exitChoice !== null) {
			const p = this.#exitPeer(this.#netmap);
			const usable = this.#exitUsable();
			s.exitNode = {
				selected: this.#exitChoice,
				usable,
				...p.node ? { peer: exitNodeStatus(p.node) } : {},
				...usable ? {} : { reason: p.reason ?? "not connected" }
			};
		}
		if (this.#authURL && (this.#state === "needs-login" || this.#state === "starting")) s.authURL = this.#authURL;
		if (this.#error) s.error = this.#error;
		if (this.#filter.stats.lastDrop) s.lastFiltered = this.#filter.stats.lastDrop;
		if (this.#netmap?.health.length) s.health = [...this.#netmap.health];
		return s;
	}
	async logout() {
		await this.#control.logout();
		await this.close();
		this.#setState("logged-out");
	}
	async close() {
		if (this.#closed) return;
		const guest = this.#guest?.close();
		this.#closed = true;
		if (this.#sweep) clearInterval(this.#sweep);
		clearTimeout(this.#retry);
		this.#sweep = null;
		for (const off of this.#offs.splice(0)) off();
		this.#teardown();
		this.#ipv4 = 0;
		this.#addresses = [];
		this.#names = /* @__PURE__ */ new Map();
		this.onPacket = null;
		this.#setState("stopped");
		await Promise.all([this.#control.stop(), guest && Promise.race([guest, new Promise((r) => setTimeout(r, 1e4))])]);
	}
	applyNetMap(nm) {
		this.#onNetMap(nm);
	}
	#onNetMap(nm) {
		if (this.#closed) return;
		if (nm.health.join("\n") !== (this.#netmap?.health ?? []).join("\n")) for (const h of nm.health) this.#log(`[tailscale] control: ${h}`);
		this.#netmap = nm;
		this.#authURL = void 0;
		this.#error = void 0;
		if (this.#wgKey !== this.#control.nodeKey) this.#rekey();
		const addrs = nm.addresses.map(stripLen);
		this.#addresses = [...addrs.filter((a) => !a.includes(":")), ...addrs.filter((a) => a.includes(":"))];
		this.#ipv4 = parseIp4(this.#addresses[0] ?? "") ?? 0;
		this.#filter.setRules(nm.packetFilter);
		this.#filter.setLocal(this.#ipv4 ? [this.#ipv4] : []);
		this.#syncPeers(nm);
		this.#buildNames(nm);
		this.#updateGuest();
		if (nm.derpMap) {
			this.#derpMap = nm.derpMap;
			for (const id of [...this.#regions.keys()]) if (!nm.derpMap.Regions[String(id)]) this.#closeRegion(id);
			if (!this.#home || !nm.derpMap.Regions[String(this.#home)]) {
				this.#home = 0;
				this.#choosing ??= this.#chooseHome().catch((e) => {
					this.#error = `derp: ${e?.message ?? e}`;
					this.#log(`[tailscale] ${this.#error}`);
				}).finally(() => {
					this.#choosing = null;
					this.#changed();
				});
			}
		}
		this.#changed();
	}
	#rekey() {
		this.#teardown();
		this.#wgKey = this.#control.nodeKey;
		this.#nodePriv = this.#control.nodePrivateKey;
		this.#disco = new DiscoKey(this.#control.discoPrivateKey);
		this.#wg = new WgDevice({
			privateKey: this.#nodePriv,
			mtu: TAILSCALE_MTU,
			send: (peer, dg) => this.#toDerp(peer, dg),
			onPacket: (_peer, ip) => this.#fromPeer(ip),
			log: (m) => this.#log(`[tailscale] ${m}`)
		});
	}
	#teardown() {
		for (const id of [...this.#regions.keys()]) this.#closeRegion(id);
		this.#home = 0;
		this.#wg?.close();
		this.#wg = null;
		this.#table.clear();
	}
	#syncPeers(nm) {
		const exit = this.#exitPeer(nm);
		this.#table.exitNode = exit.id;
		this.#table.sync(nm.peers, this.#wg, this.#log);
		const usable = this.#exitUsable();
		if (this.#exitChoice !== null && usable !== this.#exitWasUsable) this.#log(`[tailscale] exit node ${this.#exitChoice}: ${usable ? "in use" : `not usable (${exit.reason ?? "not connected"})`}`);
		this.#exitWasUsable = usable;
	}
	#exitWasUsable = false;
	#buildNames(nm) {
		const names = /* @__PURE__ */ new Map();
		const suffixes = (nm.dns?.Domains ?? []).map((d) => d.toLowerCase().replace(/\.$/, "")).filter(Boolean);
		const add = (name, addrs) => {
			if (name && !names.has(name)) names.set(name, addrs);
		};
		for (const node of [nm.self, ...nm.peers]) {
			const fqdn = (node.Name ?? "").toLowerCase().replace(/\.$/, "");
			if (!fqdn) continue;
			const addrs = node.Addresses.map(stripLen);
			add(fqdn, [...addrs.filter((a) => !a.includes(":")), ...addrs.filter((a) => a.includes(":"))]);
		}
		for (const node of [nm.self, ...nm.peers]) {
			const fqdn = (node.Name ?? "").toLowerCase().replace(/\.$/, "");
			if (!fqdn) continue;
			const addrs = names.get(fqdn);
			for (const s of suffixes) if (fqdn.endsWith(`.${s}`)) add(fqdn.slice(0, -s.length - 1), addrs);
			add(fqdn.split(".")[0], addrs);
		}
		for (const r of nm.dns?.ExtraRecords ?? []) {
			if (r.Type && r.Type !== "A" && r.Type !== "AAAA") continue;
			const n = r.Name.toLowerCase().replace(/\.$/, "");
			names.set(n, [...names.get(n) ?? [], r.Value]);
		}
		this.#names = names;
		const self = (nm.self.Name ?? "").toLowerCase().replace(/\.$/, "");
		const own = self.includes(".") ? [self.slice(self.indexOf(".") + 1)] : [];
		this.#suffixes = [.../* @__PURE__ */ new Set([...own, ...suffixes])];
	}
	#lookupRoute(dst) {
		return this.#table.lookup(dst);
	}
	#lookup(dst) {
		return this.#lookupRoute(dst)?.peer ?? null;
	}
	async #chooseHome() {
		for (;;) {
			const dm = this.#derpMap;
			if (!dm || this.#closed) return;
			if (await this.#probeHome(dm)) return;
		}
	}
	async #probeHome(dm) {
		const ids = Object.values(dm.Regions).filter((r) => !r.Avoid && !r.NoMeasureNoHome && r.Nodes?.some((n) => !n.STUNOnly)).map((r) => r.RegionID).sort((a, b) => a - b);
		if (!ids.length) throw new Error("no DERP region to use");
		let best = ids[0];
		const opened = /* @__PURE__ */ new Map();
		const latency = {};
		let probe = ids;
		const prev = this.#netmap?.self.HomeDERP || this.#control.state.homeDERP || 0;
		if (prev && ids.includes(prev)) {
			const had = this.#regions.has(prev);
			const r = this.#region(prev);
			const up = r ? await r.client.ready(PROBE_TIMEOUT_MS).then(() => true, () => false) : false;
			if (this.#closed) return true;
			if (up || ids.length === 1) {
				best = prev;
				probe = [];
			} else {
				this.#log(`[tailscale] the previous home DERP region ${prev} does not connect; probing the others`);
				if (!had && r && !r.queue.length) this.#closeRegion(prev);
				probe = ids.filter((id) => id !== prev);
				best = probe[0];
			}
		}
		if (probe.length > 1) {
			let min = 1e400;
			let first;
			const answered = new Promise((ok) => {
				first = ok;
			});
			const all = Promise.all(probe.map(async (id) => {
				const had = this.#regions.has(id);
				const r = this.#region(id);
				if (!r) return;
				if (!had) opened.set(id, r.lastUsed);
				try {
					await r.client.ready(PROBE_TIMEOUT_MS);
					const rtt = await r.client.ping(PROBE_TIMEOUT_MS);
					r.rtt = rtt;
					latency[`${id}-v4`] = rtt / 1e3;
					if (rtt < min) {
						min = rtt;
						best = id;
					}
					first();
				} catch {}
			}));
			await Promise.race([answered, all]);
			if (min !== 1e400) {
				let timer;
				await Promise.race([all, new Promise((ok) => {
					timer = setTimeout(ok, PROBE_GRACE_MS);
				})]);
				clearTimeout(timer);
			}
			if (this.#closed) return true;
			if (min === 1e400) this.#log("[tailscale] no DERP region answered a ping; using the first");
		}
		if (this.#closed) return true;
		if (this.#derpMap !== dm) return false;
		this.#home = best;
		if (!this.#region(best)) throw new Error(`DERP region ${best} has no node`);
		for (const r of [...this.#regions.values()]) if (r.id !== best && !r.queue.length && opened.get(r.id) === r.lastUsed) this.#closeRegion(r.id);
		else r.client.notePreferred(r.id === best);
		this.#log(`[tailscale] home DERP region ${best} (${dm.Regions[String(best)]?.RegionCode ?? "?"})`);
		this.#changed();
		for (let delay = 1e3; !this.#closed && this.#home === best && this.#derpMap === dm; delay = Math.min(delay * 2, 3e4)) try {
			await this.#control.setPreferredDERP(best, Object.keys(latency).length ? latency : void 0);
			if (this.#netmap?.self.HomeDERP !== best) await new Promise((ok) => {
				this.#retry = setTimeout(ok, HOME_ECHO_MS);
				this.#retry.unref?.();
			});
			if (this.#home === best) this.#reported = best;
			break;
		} catch (e) {
			this.#log(`[tailscale] reporting the home DERP: ${e?.message ?? e}`);
			await new Promise((ok) => {
				this.#retry = setTimeout(ok, delay);
				this.#retry.unref?.();
			});
		}
		this.#changed();
		return this.#derpMap === dm || this.#closed;
	}
	#region(id) {
		let r = this.#regions.get(id);
		if (r) return r;
		const reg = this.#derpMap?.Regions[String(id)];
		const nodes = (reg?.Nodes ?? []).filter((n) => !n.STUNOnly);
		if (!reg || !nodes.length || !this.#nodePriv) return void 0;
		const [url, ...fallbackURLs] = nodes.map((node) => this.#opts.derpURL?.(node, reg) ?? defaultDerpURL(node, this.controlURL));
		const region = {
			id,
			client: null,
			lastUsed: Date.now(),
			queue: []
		};
		region.client = new DerpClient({
			url,
			fallbackURLs,
			privateKey: this.#nodePriv,
			WebSocket: this.#opts.WebSocket,
			preferred: id === this.#home,
			appName: "unkernel",
			log: (m) => this.#log(`[tailscale] ${m}`),
			onPacket: (src, data) => this.#fromDerp(region, src, data),
			onState: (s, detail) => {
				if (s === "connected") {
					for (const [dst, dg] of region.queue.splice(0)) if (!region.client.send(dst, dg)) this.stats.derpDropped++;
					if (this.#error?.startsWith(`derp ${id}: `)) this.#error = void 0;
				} else if (s === "disconnected" && detail && region.id === this.#home) this.#error = `derp ${id}: ${detail}`;
				this.#changed();
			}
		});
		this.#regions.set(id, region);
		region.client.start();
		this.#changed();
		return region;
	}
	#closeRegion(id) {
		const r = this.#regions.get(id);
		if (!r) return;
		this.#regions.delete(id);
		r.client.close();
		r.queue.length = 0;
	}
	#sweepRegions() {
		const old = Date.now() - REGION_IDLE_MS;
		let closed = false;
		for (const r of [...this.#regions.values()]) {
			if (r.id === this.#home || !this.#home || r.lastUsed >= old) continue;
			this.#log(`[tailscale] closing idle DERP region ${r.id}`);
			this.#closeRegion(r.id);
			closed = true;
		}
		if (closed) this.#changed();
	}
	#toDerp(peerKey, dg) {
		const id = this.#table.peers.get(hex(peerKey))?.node.HomeDERP || this.#home;
		const r = id ? this.#region(id) ?? (this.#home ? this.#region(this.#home) : void 0) : void 0;
		if (!r) {
			this.stats.derpDropped++;
			return;
		}
		r.lastUsed = Date.now();
		if (r.client.state === "connected") {
			if (!r.client.send(peerKey, dg)) this.stats.derpDropped++;
			return;
		}
		if (r.queue.length >= QUEUE_PER_REGION) {
			r.queue.shift();
			this.stats.derpDropped++;
		}
		r.queue.push([peerKey.slice(), dg]);
	}
	#fromDerp(region, src, data) {
		region.lastUsed = Date.now();
		if (looksLikeDisco(data)) return this.#onDisco(region, src, data);
		this.#wg?.receive(src, data);
	}
	#onDisco(region, src, data) {
		const peer = this.#table.peers.get(hex(src));
		const sender = discoSender(data);
		if (!peer?.disco || !this.#disco || !sender || hex(sender) !== hex(peer.disco)) return;
		const now = Date.now();
		if (now - peer.pongWindow >= 1e3) {
			peer.pongWindow = now;
			peer.pongs = 0;
		}
		if (peer.pongs >= PONGS_PER_SECOND) return;
		const r = this.#disco.answerPing(data, derpMagicAddr(region.id), peer.disco);
		if (!r) return;
		peer.pongs++;
		if (region.client.send(src, r.pong)) this.stats.discoPongs++;
	}
	#fromPeer(ip) {
		this.stats.rxPackets++;
		this.stats.rxBytes += ip.length;
		if (ip[0] >> 4 !== 4) {
			this.stats.ipv6Dropped++;
			return;
		}
		const ihl = (ip[0] & 15) * 4;
		if (this.#table.reserved(u32(ip, 12))) {
			this.stats.filtered++;
			return;
		}
		if (ip[9] === PROTO_TSMP && u32(ip, 16) === this.#ipv4) return this.#tsmp(ip, ihl);
		if (!this.#filter.allowIn(ip)) return;
		const consumer = this.onPacket;
		if (ip[9] === PROTO_ICMP && ip[ihl] === 8 && (this.#opts.answerPings ?? !consumer)) return this.#echoReply(ip, ihl);
		consumer?.(ip);
	}
	#tsmp(ip, ihl) {
		if (ip.length < ihl + 9 || ip[ihl] !== 112) return;
		const r = ipv4Packet(this.#ipv4, u32(ip, 12), PROTO_TSMP, 11);
		r[20] = 111;
		r.set(ip.subarray(ihl + 1, ihl + 9), 21);
		if (this.#wg?.sendPacket(r)) this.stats.tsmpPongs++;
	}
	#echoReply(ip, ihl) {
		const total = Math.min(ip.length, ip[2] << 8 | ip[3]);
		if (total < ihl + 8) return;
		const msg = ip.subarray(ihl, total);
		const r = ipv4Packet(this.#ipv4, u32(ip, 12), PROTO_ICMP, msg.length);
		r.set(msg, 20);
		r[20] = 0;
		r[22] = r[23] = 0;
		const c = checksum(r, 20, msg.length);
		r[22] = c >> 8;
		r[23] = c & 255;
		if (this.#wg?.sendPacket(r)) this.stats.echoReplies++;
	}
	#setState(s) {
		if (this.#state === s) return;
		this.#state = s;
		this.#changed();
	}
	#changed() {
		if (!this.#closed && this.#state !== "stopped" && this.#state !== "logged-out" && this.#state !== "idle") {
			const cs = this.#control.status;
			const home = this.#regions.get(this.#home);
			const next = cs === "needs-login" ? "needs-login" : cs === "needs-machine-auth" ? "needs-machine-auth" : !this.#netmap ? "starting" : home?.client.state === "connected" && this.#ipv4 && (this.#reported === this.#home || this.#netmap.self.HomeDERP === this.#home) ? "running" : "connecting";
			if (next !== this.#state) {
				this.#state = next;
				this.#log(`[tailscale] ${next}${next === "running" ? `: ${this.#addresses.join(", ")} (${this.#netmap?.name})` : ""}`);
			}
		}
		if (this.#statusQueued) return;
		this.#statusQueued = true;
		queueMicrotask(() => {
			this.#statusQueued = false;
			const s = this.status();
			try {
				this.#opts.onStatus?.(s);
			} catch {}
			for (const fn of [...this.#listeners]) try {
				fn(s);
			} catch {}
		});
	}
};
function u32(b, o) {
	return (b[o] << 24 | b[o + 1] << 16 | b[o + 2] << 8 | b[o + 3]) >>> 0;
}
function ip4str(n) {
	return `${n >>> 24}.${n >>> 16 & 255}.${n >>> 8 & 255}.${n & 255}`;
}
const stripLen = (p) => p.replace(/\/\d+$/, "");
function fmtRange(r) {
	const size = r.hi - r.lo + 1;
	const bits = 32 - Math.log2(size);
	return Number.isInteger(bits) ? `${ip4str(r.lo)}/${bits}` : `${ip4str(r.lo)}-${ip4str(r.hi)}`;
}
function nodeName(n) {
	return (n.Name ?? "").replace(/\.$/, "") || n.ComputedName || n.Hostinfo?.Hostname || String(n.ID);
}
function exitNodeStatus(n) {
	return {
		id: n.ID,
		name: nodeName(n),
		hostname: n.Hostinfo?.Hostname ?? "",
		address: n.Addresses.map(stripLen).find((a) => !a.includes(":")) ?? "",
		online: n.Online ?? null
	};
}
function checksum(b, off, len) {
	let s = 0;
	const end = off + len;
	let i = off;
	for (; i + 1 < end; i += 2) s += b[i] << 8 | b[i + 1];
	if (i < end) s += b[i] << 8;
	while (s > 65535) s = (s & 65535) + (s >>> 16);
	return ~s & 65535;
}
function ipv4Packet(src, dst, proto, len) {
	const r = new Uint8Array(20 + len);
	r[0] = 69;
	r[2] = 20 + len >> 8;
	r[3] = 20 + len & 255;
	r[8] = 64;
	r[9] = proto;
	for (let i = 0; i < 4; i++) {
		r[12 + i] = src >>> 24 - 8 * i & 255;
		r[16 + i] = dst >>> 24 - 8 * i & 255;
	}
	const c = checksum(r, 0, 20);
	r[10] = c >> 8;
	r[11] = c & 255;
	return r;
}
export { EXIT_FALLBACK_RESOLVERS, TAILNET_RANGE, TAILSCALE_MTU, TailscaleClient, defaultDerpURL, tailscaleFromSpec };
