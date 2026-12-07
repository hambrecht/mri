// Builds the site copy of the LT-DETR walkthrough notebook: title cell, source note, no H1.
// Usage: node _tools/nbcopy.js <LT-DETR>/notebooks/walkthrough.ipynb workflow/lt-detr-walkthrough.ipynb
const fs = require("fs");
const [src, dst] = process.argv.slice(2);
const nb = JSON.parse(fs.readFileSync(src, "utf8"));
const lines = s => s.split(/(?<=\n)/);
for (const c of nb.cells) if (typeof c.source === "string") c.source = lines(c.source);
const c0 = nb.cells[0];
c0.source = lines(c0.source.join("").replace(/^# LT-DETR for moose and deer detection: a walkthrough\s*\n/, ""));
const yaml = ["---\n", "title: \"Python workflow: automated detection of moose and deer with LT-DETR\"\n", "---\n"];
const note = "Source: the code repository [hambrecht/LT-DETR](https://github.com/hambrecht/LT-DETR) ([`notebooks/walkthrough.ipynb`](https://github.com/hambrecht/LT-DETR/blob/main/notebooks/walkthrough.ipynb)), a fork of the original code by Hiroto Goto ([higo522/LT-DETR](https://github.com/higo522/LT-DETR)). The notebook is shown here with its saved outputs; to run it, clone the repository and follow its README.";
nb.cells = [{ cell_type: "raw", metadata: {}, source: yaml }, { cell_type: "markdown", metadata: {}, source: [note] }, ...nb.cells];
fs.writeFileSync(dst, JSON.stringify(nb, null, 1));
