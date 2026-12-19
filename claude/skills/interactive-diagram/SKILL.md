---
name: interactive-diagram
description: Use when Adrian wants an interactive architecture diagram, or a static one (Mermaid, a PNG) turned into one: "make an interactive diagram", "expandable architecture diagram", "diagram I can embed in Notion", or a diagram too dense for Mermaid. Builds one self-contained HTML page with collapsible groups, levels, expandable component notes, coloured edges, zoom and pan, from a data spec in template.html.
---

# Interactive diagram

**This file is a prompt, not a doc.**

One HTML file, no external scripts or fonts. The engine in `template.html` renders a `DIAGRAM` spec between `// BEGIN DIAGRAM` and `// END DIAGRAM`; the spec's comments document its fields, and the template's example shows each one in use.

## Build

1. **Gather the model before drawing.** Components, the groups they sit in, and every edge: what flows, between which components, protected how. Check facts against code or a live system; a diagram reads as authoritative.
2. **Copy `template.html`** to where the diagram lives (next to the doc it serves), and replace only the spec between the markers.
3. **Run `check.sh <file> <levels>`.** It prints the edges drawn at each level; `failed` means the script threw, usually an edge naming an unknown id.
4. **Look at the layout yourself** at the default level and one either side: render a PNG with headless Chrome (`--screenshot`, `--window-size=1500,1000`, `#level=N` in the URL) and Read it. Fix hidden labels with row `gap`, overlapping labels with an edge's `at`, misplaced boxes with row `justify`/`align` or by reordering. Adrian opens the page himself, so don't show him screenshots unless he asks.

## Modelling rules

- **Groups are levels.** Nesting depth sets the level buttons, so nest by zoom level (region, then host, then VM), not by team. Set `defaultLevel` to the shallowest level that shows the component the diagram is about.
- **Box colour says who owns or what kind of thing** (our component, user or tenant, data store, key material); a solid `frame` marks a trust boundary.
- **Multiplicity is shape, not colour:** `many: true` stacks a box; an edge's `count` draws one line per instance.
- **Edge colour carries one property** (`wires`), usually how the link is protected; `rank` picks the colour when collapsing merges edges, so rank the weakest highest. Line pattern (`kinds`) carries a second, such as runtime traffic against provisioning.
- **Labels say what flows** ("issue key", "file data"), not the protocol: the colour carries that.
- **Notes hold what the box can't:** names, paths, ports, limits. One home per fact: a fact about a store goes on the store, not on each reader.
- **A store or a secret gets its own box** when the question "where does X live, and who reads it" matters.

## Notion

Notion embeds an uploaded HTML file; no hosting is needed. Ask before writing to a page.

1. `notion-create-file-upload` with the filename.
2. POST the file to the returned `upload_url` as multipart field `file`, with the returned headers: `curl -X POST "$URL" -H "authorization: ..." -F 'file=@diagram.html;type=text/html'`.
3. `notion-update-page` with `insert_content` and `<embed source="file-upload://<id>" />`.

The embed shows the uploaded copy, so each change needs a new upload and the old embed replaced. Commit the HTML next to its doc first, so the page and the repository hold the same version.

## Engine changes

Improve the engine in `template.html`, then carry it into a diagram by replacing everything outside the markers. Rerun `check.sh` on the template's example and on the diagram afterwards.
