import { afterAll, expect, test } from "bun:test";
import { mkdtemp, readdir, readFile, rm, stat, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { renderDiagram } from "../render";

const cache = await mkdtemp(join(tmpdir(), "omp-typst-test-"));
const oldCache = process.env.XDG_CACHE_HOME;
process.env.XDG_CACHE_HOME = cache;
afterAll(async () => {
  if (oldCache === undefined) delete process.env.XDG_CACHE_HOME;
  else process.env.XDG_CACHE_HOME = oldCache;
  await rm(cache, { recursive: true, force: true });
});

const math = `#set page(width: auto, height: auto, margin: 12pt, fill: none)
#set text(size: 14pt, fill: rgb("#498394"))
#let node(body) = box(inset: 10pt, stroke: 0.9pt + rgb("#498394"), radius: 5pt, body)
#grid(columns: (auto, auto, auto), align: center + horizon, gutter: 10pt,
  node[$x : T$], $arrow.r.long^(f)$, node[$f(x) : U$])
#v(8pt)
$ forall x : T, quad g(f(x)) = x $
`;

test("renders typeset math with private, separate artifacts and escaped image attributes", async () => {
  const first = await renderDiagram(math, 'Map "f" <T> & inverse');
  const second = await renderDiagram(math, "Second diagram");
  expect(first.svgPath).not.toBe(second.svgPath);
  expect(await readFile(first.sourcePath, "utf8")).toBe(math);
  const svg = await readFile(first.svgPath, "utf8");
  expect(svg).toContain("<svg");
  expect(svg).toContain("<path");
  expect(first.image).toContain('alt="Map &quot;f&quot; &lt;T&gt; &amp; inverse"');
  expect((await stat(dirname(first.svgPath))).mode & 0o777).toBe(0o700);
  expect((await stat(first.svgPath)).mode & 0o777).toBe(0o600);
  expect((await stat(first.sourcePath)).mode & 0o777).toBe(0o600);
});

test("reports malformed source with the compiler location and cleans failed artifacts", async () => {
  const root = join(cache, "omp", "typst-diagrams");
  const before = await readdir(root);
  await expect(renderDiagram("#let broken = (", "Broken")).rejects.toThrow(/diagram\.typ:1:.*error:/);
  expect(await readdir(root)).toEqual(before);
});

test("denies files outside the source root, including parent traversal", async () => {
  await writeFile(join(cache, "private.txt"), "private sentinel");
  await expect(renderDiagram('#read("../private.txt")', "Traversal")).rejects.toThrow(/escape the project root/);
  await expect(renderDiagram('#read("/etc/passwd")', "Absolute file")).rejects.toThrow(/file not found/);
});

test("cannot download remote packages", async () => {
  await expect(renderDiagram('#import "@preview/cetz:0.3.4": *', "Remote package")).rejects.toThrow(/failed to download package/);
});

test("rejects multiple pages rather than silently dropping content", async () => {
  await expect(renderDiagram("First#pagebreak()Second", "Two pages")).rejects.toThrow(/multiple pages|page number/);
});

test("rejects oversized dimensions and cancels a running compilation", async () => {
  await expect(renderDiagram("#set page(width: 2000pt, height: 20pt)\nx", "Too wide")).rejects.toThrow(/1500 × 1500/);
  const controller = new AbortController();
  // Real cancellation targets an external compiler process; fake timers cannot advance that process.
  const timer = setTimeout(() => controller.abort(new Error("Cancelled running compile")), 100);
  try {
    await expect(renderDiagram("#for n in range(10000) { for m in range(10000) { let x = calc.sin(n * m) } }", "Long compilation", controller.signal)).rejects.toThrow("Cancelled running compile");
  } finally {
    clearTimeout(timer);
  }
});

test("rejects empty or oversized input and respects cancellation", async () => {
  await expect(renderDiagram(" ", "Empty")).rejects.toThrow(/1–65536 bytes/);
  await expect(renderDiagram("a".repeat(65537), "Too big")).rejects.toThrow(/1–65536 bytes/);
  await expect(renderDiagram(math, "Cancelled", AbortSignal.abort(new Error("Cancelled")))).rejects.toThrow("Cancelled");
});
