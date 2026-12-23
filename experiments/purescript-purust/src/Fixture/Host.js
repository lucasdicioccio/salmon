import { readFileSync } from "node:fs";

export const args = () => process.argv.slice(2);
export const nowMs = () => performance.now();
export const statusKb = (name) => () => {
  try {
    const m = readFileSync("/proc/self/status", "utf8").match(new RegExp(`^${name}:\\s+(\\d+)`, "m"));
    return m ? Number(m[1]) : 0;
  } catch {
    return 0;
  }
};
