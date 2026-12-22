const M = (1n << 64n) - 1n;
const mix = (z0) => {
  const z1 = ((z0 ^ (z0 >> 30n)) * 0xbf58476d1ce4e5b9n) & M;
  const z2 = ((z1 ^ (z1 >> 27n)) * 0x94d049bb133111ebn) & M;
  return z2 ^ (z2 >> 31n);
};

export const drawT = (seed) => (layer) => (p) => (j) => {
  const key = (mix((mix(BigInt(seed) ^ 0x243f6a8885a308d3n) + BigInt(layer)) & M) + BigInt(p)) & M;
  const t = mix((key + ((BigInt(j) * 0x9e3779b97f4a7c15n) & M)) & M) % BigInt(j);
  return 1 + Number(t);
};

export const drawSalted = (seed) => (which) => (others) => {
  const salt = which === 0 ? 0x13198a2e03707344n : 0xa4093822299f31d0n;
  return Number(mix(BigInt(seed) ^ salt) % BigInt(others));
};

export const mulAddMod = (a) => (x) => (b) => (m) =>
  Number((BigInt(a) * BigInt(x) + BigInt(b)) % BigInt(m));
