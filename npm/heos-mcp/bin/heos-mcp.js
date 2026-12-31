#!/usr/bin/env node
// Starts the heosd binary for this system. npm has installed it as one of
// the optional dependencies: on a Raspberry Pi, heos-mcp-linux-arm64.
//   heos-mcp        talk over stdin and stdout, as an MCP client expects
//   heos-mcp http   listen on http://localhost:3000/mcp
import { spawn } from "node:child_process";
import { createRequire } from "node:module";

const target = `${process.platform}-${process.arch}`;

const fail = (why) => {
  console.error(`heos-mcp: ${why}`);
  process.exit(1);
};

const findBinary = () => {
  try {
    return createRequire(import.meta.url).resolve(`heos-mcp-${target}/heosd`);
  } catch {
    return fail(
      `no binary for ${target}. There are ones for darwin-arm64, linux-x64 and linux-arm64 (glibc). ` +
        "If yours is among them, install again without --omit=optional.",
    );
  }
};

const args = process.argv.slice(2);
const child = spawn(findBinary(), args.length > 0 ? args : ["stdio"], { stdio: "inherit" });

const signals = ["SIGINT", "SIGTERM", "SIGHUP"];
for (const signal of signals) process.on(signal, () => child.kill(signal));
child.on("error", (e) => fail(e.message));
child.on("exit", (code, signal) => {
  if (signal === null) process.exit(code);
  // Ended by a signal: end by the same one, so that whoever started us sees why.
  for (const s of signals) process.removeAllListeners(s);
  process.kill(process.pid, signal);
});
