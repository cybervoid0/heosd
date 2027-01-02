#!/usr/bin/env node
// Starts the heosd binary for this system. npm has installed it as one of
// the optional dependencies: on a Raspberry Pi, heos-mcp-linux-arm64.
//   heos-mcp        talk over stdin and stdout, as an MCP client expects
//   heos-mcp http   listen on http://localhost:3000/mcp
import { spawn } from "node:child_process";
import { createRequire } from "node:module";

const onWindows = process.platform === "win32";
// Windows on ARM runs programs for x64 as well, so there is one binary for both.
const target = onWindows && process.arch === "arm64" ? "win32-x64" : `${process.platform}-${process.arch}`;
// npm took the plain name of the Windows package for spam.
const binaryPackage = `${onWindows ? "@shenshin/" : ""}heos-mcp-${target}`;

const fail = (why) => {
  console.error(`heos-mcp: ${why}`);
  process.exit(1);
};

const findBinary = () => {
  try {
    return createRequire(import.meta.url).resolve(`${binaryPackage}/heosd${onWindows ? ".exe" : ""}`);
  } catch {
    return fail(
      `no binary for ${target}. There are ones for darwin-arm64, linux-x64, linux-arm64 (glibc) and win32-x64. ` +
        "If yours is among them, install again without --omit=optional.",
    );
  }
};

const usage = `Usage: heos-mcp [stdio | http]

  stdio   talk over stdin and stdout, as an MCP client expects (default)
  http    listen on http://localhost:3000/mcp

Settings are read from ${onWindows ? "%APPDATA%\\heosd\\config.yaml" : "~/.config/heosd/config.yaml"}, if there is one.`;

const args = process.argv.slice(2);
if (args.length === 1 && ["--help", "-h", "help"].includes(args[0])) {
  console.log(usage);
  process.exit(0);
}
const [mode = "stdio", ...rest] = args;
if (!["stdio", "http"].includes(mode) || rest.length > 0) fail(`cannot understand "${args.join(" ")}".\n\n${usage}`);

const child = spawn(findBinary(), [mode], { stdio: "inherit" });

const signals = ["SIGINT", "SIGTERM", "SIGHUP"];
for (const signal of signals) process.on(signal, () => child.kill(signal));
child.on("error", (e) => fail(e.message));
child.on("exit", (code, signal) => {
  if (signal === null) process.exit(code);
  // Ended by a signal: end by the same one, so that whoever started us sees why.
  for (const s of signals) process.removeAllListeners(s);
  process.kill(process.pid, signal);
});
