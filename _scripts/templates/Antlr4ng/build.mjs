import { spawnSync } from "node:child_process";

const windows = process.platform === "win32";
const command = windows ? "pwsh" : "bash";
const args = windows
    ? ["-NoProfile", "-File", "build.ps1"]
    : ["build.sh"];
const result = spawnSync(command, args, { stdio: "inherit" });

if (result.error) {
    console.error(result.error);
    process.exit(1);
}
process.exit(result.status ?? 1);
