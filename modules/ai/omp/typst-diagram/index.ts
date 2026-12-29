import type { ExtensionAPI } from "@oh-my-pi/pi-coding-agent";
import { renderDiagram } from "./render";

const guidance = `Use typst_diagram automatically for diagrams with typeset math, equations in nodes or arrows, or precise mathematical layouts. Prefer it over hand-written SVG for those diagrams; keep Mermaid for ordinary flows and sequences. Use this tool instead of a manual Typst compile-and-preview workflow. Do not ask the user to compile anything.
Pass a complete, self-contained Typst document. Start with #set page(width: auto, height: auto, margin: 12pt, fill: none) and #set text(size: 14pt, fill: rgb("#498394")). Use built-in box/grid/stack/line and math; packages, network access and external files are unavailable. Keep diagrams small (roughly 720pt wide or less), on one page. Use arrows such as $arrow.r.long$ with math labels.
Display each diagram exactly once. After success, include the returned <img> tag verbatim, alone on a line in the final reply only, not in commentary. OMP renders it inline. Unless the user explicitly requests a preview, do not preview the generated diagram with read on an SVG :img path, eval image output, or another image-display tool: those previews are also visible to the user and would duplicate the final image. Successful compilation does not need a separate preview read. If a diagram has already been displayed by a tool or in commentary, do not embed it again in the final reply. Do not also repeat the diagram as code or prose. On failure, fix the source using the compiler diagnostic and retry; if it still fails, report the actual error, never a fake image.`;

export default function typstDiagram(pi: ExtensionAPI) {
  const z = pi.zod;
  pi.registerTool({
    name: "typst_diagram",
    label: "Typst Diagram",
    description: "Render a local Typst math diagram to SVG for an OMP reply. " + guidance,
    loadMode: "essential",
    approval: "read",
    parameters: z.object({
      source: z.string().min(1).max(65536).describe("Complete single-page Typst source, including auto-sized page settings. Maximum 64 KiB; no imports or external files."),
      alt: z.string().min(1).max(500).describe("Short accessible description of the diagram."),
    }),
    async execute(_id, params, signal) {
      const diagram = await renderDiagram(params.source, params.alt, signal);
      return {
        content: [{ type: "text", text: diagram.image }],
        details: { sourcePath: diagram.sourcePath, svgPath: diagram.svgPath },
      };
    },
  });

  pi.on("before_agent_start", () => ({
    message: { customType: "typst-diagram-guidance", content: guidance, display: false, attribution: "system" },
  }));
}
