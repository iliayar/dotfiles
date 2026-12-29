import { execFile } from "node:child_process";
import { chmod, mkdir, mkdtemp, open, realpath, rm, stat, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { isAbsolute, join } from "node:path";
import { promisify } from "node:util";

const exec = promisify(execFile);
const maxSourceBytes = 64 * 1024;
const maxSvgBytes = 2 * 1024 * 1024;

export async function renderDiagram(source: string, alt: string, signal?: AbortSignal) {
  signal?.throwIfAborted();
  if (!source.trim() || Buffer.byteLength(source) > maxSourceBytes) {
    throw new Error("Typst source must contain 1–65536 bytes.");
  }
  const executable = Bun.which("typst");
  if (!executable) throw new Error("Typst is missing. Activate the dotfiles OMP configuration first.");
  const typst = await realpath(executable);
  const xdgCache = process.env.XDG_CACHE_HOME;
  const cache = join(xdgCache && isAbsolute(xdgCache) ? xdgCache : join(homedir(), ".cache"), "omp", "typst-diagrams");
  await mkdir(cache, { recursive: true, mode: 0o700 });
  const work = await mkdtemp(join(cache, "diagram-"));
  let complete = false;
  try {
    const root = join(work, "source");
    const packages = join(work, "packages");
    await mkdir(root, { mode: 0o700 });
    await mkdir(packages, { mode: 0o700 });
    await writeFile(join(root, "diagram.typ"), source, { mode: 0o600 });

    const linux = process.platform === "linux";
    const sandboxRoot = linux ? "/work" : work;
    const inputRoot = join(sandboxRoot, "source");
    const output = join(sandboxRoot, "diagram.svg");
    const compile = [typst, "compile", "--root", inputRoot, "--ignore-system-fonts",
      "--package-path", join(sandboxRoot, "packages"), "--package-cache-path", join(sandboxRoot, "packages"),
      "--creation-timestamp", "0", "--jobs", "1", "--diagnostic-format", "short",
      join(inputRoot, "diagram.typ"), output];
    let command: string;
    let args: string[];
    if (linux) {
      const bwrap = Bun.which("bwrap");
      if (!bwrap || !typst.startsWith("/nix/store/")) {
        throw new Error("Typst diagrams require bubblewrap and Nix-provided Typst; no unsandboxed fallback is allowed.");
      }
      command = bwrap;
      args = ["--unshare-all", "--die-with-parent", "--new-session", "--cap-drop", "ALL",
        "--ro-bind", "/nix/store", "/nix/store", "--bind", work, "/work",
        "--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp", "--chdir", "/work",
        "--clearenv", "--setenv", "HOME", "/work", "--setenv", "TMPDIR", "/tmp", "--", ...compile];
    } else if (process.platform === "darwin") {
      command = "/usr/bin/sandbox-exec";
      // Sandbox paths are quoted as Scheme strings, not shell fragments. No network rule is granted.
      const profile = '(version 1)(deny default)(allow process-exec process-fork sysctl-read mach-lookup)' +
        '(allow file-read* (subpath "/nix/store") (subpath "/System/Library") (subpath "/usr/lib")' +
        ' (literal "/dev/urandom") (subpath ' + JSON.stringify(work) + '))' +
        '(allow file-write* (subpath ' + JSON.stringify(work) + '))';
      args = ["-p", profile, ...compile];
    } else {
      throw new Error("Typst diagrams require Linux/bubblewrap or macOS/sandbox-exec; no unsandboxed fallback is allowed.");
    }

    try {
      await exec(command, args, {
        cwd: work, env: { HOME: work, TMPDIR: work, PATH: "/usr/bin:/bin" },
        timeout: 10_000, killSignal: "SIGKILL", maxBuffer: 256 * 1024, signal,
      });
    } catch (error) {
      signal?.throwIfAborted();
      const failure = error as Error & { stderr?: string; killed?: boolean };
      throw new Error("Typst diagram compilation failed" + (failure.killed ? " (10s/resource limit)" : "") +
        ":\n" + (failure.stderr?.trim() || failure.message));
    }

    const svgPath = join(work, "diagram.svg");
    if ((await stat(svgPath)).size > maxSvgBytes) throw new Error("Typst SVG exceeds the 2 MiB limit.");
    const file = await open(svgPath, "r");
    const header = Buffer.alloc(512);
    try {
      await file.read(header, 0, header.length, 0);
    } finally {
      await file.close();
    }
    const tag = header.toString("utf8").match(/<svg\b[^>]*>/)?.[0] ?? "";
    const width = Number(tag.match(/\bwidth="([\d.]+)pt"/)?.[1]);
    const height = Number(tag.match(/\bheight="([\d.]+)pt"/)?.[1]);
    if (!(width > 0 && height > 0 && width <= 1500 && height <= 1500)) {
      throw new Error("Typst diagram must fit within 1500 × 1500 pt; use an auto-sized page for a single diagram.");
    }
    await chmod(svgPath, 0o600);
    await rm(packages, { recursive: true });
    complete = true;
    const [imageSource, imageAlt] = [svgPath, alt].map(value =>
      value.replaceAll("&", "&amp;").replaceAll('"', "&quot;").replaceAll("<", "&lt;").replaceAll(">", "&gt;"));
    return {
      sourcePath: join(root, "diagram.typ"), svgPath,
      image: '<img src="' + imageSource + '" alt="' + imageAlt + '">',
    };
  } finally {
    if (!complete) await rm(work, { recursive: true, force: true });
  }
}
