const M = (1n << 64n) - 1n;
const enc = new TextEncoder();
const fnv = (h, bytes) => {
  for (const b of bytes) h = ((h ^ BigInt(b)) * 0x100000001b3n) & M;
  return h;
};
const finish = (z0) => {
  const z1 = ((z0 ^ (z0 >> 30n)) * 0xbf58476d1ce4e5b9n) & M;
  const z2 = ((z1 ^ (z1 >> 27n)) * 0x94d049bb133111ebn) & M;
  return z2 ^ (z2 >> 31n);
};
const DIGITS = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";

export const hashText = (kind) => (key) => {
  const h = finish(fnv(fnv(fnv(0xcbf29ce484222325n, enc.encode(kind)), [0]), enc.encode(key)));
  let out = "";
  for (let i = 10n; i >= 0n; i--) out += DIGITS[Number((h >> (6n * i)) & 63n)];
  return out;
};

export const bucket = (text) => Number((fnv(0xcbf29ce484222325n, enc.encode(text)) >> 20n) & 0x3fffffffn);
