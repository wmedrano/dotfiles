---
name: explainer
description: >-
  Generate a clear, visually structured HTML explanation of a concept, codebase,
  architecture, or algorithm in a Warm Paper & Oxblood editorial style with
  light/dark mode. Invoke explicitly with /explainer.
disable-model-invocation: true
---

# HTML Explainer

Explain the requested topic by generating a single, polished HTML page saved to `/tmp/explainer-<topic-slug>.html`.

## Steps

1. **Gather & verify context**:
   - If the topic involves the current repository, read the relevant files first so every claim, symbol, and architectural detail is grounded in actual code.
   - Cite concrete file paths and line numbers when explaining local code.

2. **Choose a structure that fits the topic**:
   - Do not force a single rigid template onto every subject. Adapt the organization to what makes the topic click fastest:
     - **Codebase / architecture:** high-level mental model -> system diagram -> request/data flow walkthrough -> key files & invariants.
     - **Algorithm / protocol:** intuition & problem statement -> visual trace or worked example -> step-by-step mechanics -> complexity & edge cases.
     - **Concepts / design trade-offs:** core idea -> side-by-side comparison table -> visual model -> when to use which.
     - **Diff / change:** motivation -> before/after diagram -> key changes & implications.

3. **Generate the HTML file**:
   - Read and build from [resources/template.html](./resources/template.html) to maintain a consistent **Warm Paper & Oxblood editorial design** (Valley Sans typography, centered `66ch` prose column with symmetric `840px` breakout for figures/code/tables, clean horizontal-rule tables, and automatic light/dark mode with a manual toggle).
   - Write a single HTML file to `/tmp/explainer-<topic-slug>.html` (use a short, lowercase, hyphenated slug).
   - **Diagrams & visual models:** Actively use inline SVG or Mermaid diagrams to illustrate architecture, data flow, state transitions, and relationships. In inline SVGs, use the template's CSS variables (`var(--bg)`, `var(--surface-alt)`, `var(--ink)`, `var(--ink-muted)`, `var(--rule)`, `var(--accent)`) so diagrams adapt cleanly to both light and dark mode.
   - **Optional CDN libraries:** You may include lightweight CDN libraries (such as Mermaid.js, Highlight.js, or KaTeX) when they genuinely improve the explanation; omit any library you don't use.
   - Verify that all inline SVG, Mermaid blocks, HTML tags, and any embedded scripts are well-formed.

4. **Deliver the result**:
   - Do **not** auto-launch a browser.
   - Reply in chat with a clickable `file:///tmp/explainer-<topic-slug>.html` link and a brief 2–3 sentence TL;DR summarizing the explanation.
