# Creating Quarto Slide Decks from a Source PDF

This guide documents a general, repeatable workflow for distilling a long-form PDF (such as a research paper, technical report, or monograph) into a concise Quarto RevealJS slide deck—complete with cropped figures from the source document and a matching PDF export.

---

## 1. Relationship to the `quarto-slides` Skill

This workflow is a direct **upstream extension** of the `quarto-slides` skill:

| Stage | Covered by `quarto-slides` | Added by PDF-to-Slides Workflow |
| :--- | :--- | :--- |
| **Source ingestion** | Assumes content is authored directly or comes from an R pipeline | Extracts text, bookmarks/outline, and figure indices from an existing PDF |
| **Content synthesis** | — | Distills a long document into a concise executive/scientific summary rather than reproducing full text |
| **Image capture** | Links external figures or R-generated PNGs | Renders selected PDF pages at high DPI, crops margins/headers/captions, and saves standalone PNGs under `images/` |
| **Deck authoring & styling** | RevealJS YAML, `custom.scss`, Slide 2 TOC (`#outline`), `.compact-slide`, `.columns`, stat cards, callouts, Mermaid | Reuses all `quarto-slides` conventions unchanged |
| **Rendering & verification** | `quarto render <deck>.qmd`, TOC `#anchor` validation, relative link checks | Adds visual inspection of embedded cropped figures |
| **PDF export** | Headless Chrome against `<deck>.html?print-pdf` | Reuses headless Chrome export and adds page-by-page visual inspection for overflow or clipping |

In short, `quarto-slides` governs **how the deck is structured, styled, rendered, and exported**; the PDF workflow adds the **source extraction and figure-harvesting front end** that feeds into it.

---

## 2. Recommended Output Layout

Keep each generated deck self-contained in its own directory:

```text
<output-dir>/
├── custom.scss          # Bundled RevealJS theme from quarto-slides
├── <deck>.qmd           # Quarto RevealJS source
├── <deck>.html          # Standalone HTML (embed-resources: true)
├── <deck>.pdf           # Landscape PDF exported from RevealJS
└── images/              # Cropped high-DPI PNG figures extracted from the PDF
    ├── fig01_<slug>.png
    └── ...
```

---

## 3. Step-by-Step Workflow

### Step 1: Extract Text, Outline, and Figure Index
Before drafting slides, extract the document's page-indexed text and table of contents so all numbers, claims, and citations are empirically grounded in the source PDF:

- **Small PDFs**: Read text or page images directly with standard PDF readers or CLI utilities (`pdftotext`, `pdfinfo`).
- **Large or scanned/OCR'd PDFs**: On macOS, a lightweight Swift script using native `PDFKit` (`PDFDocument`) extracts page counts, PDF outlines, and per-page text with `=== PAGE N ===` markers into a temporary scratch file without external dependencies.
- **Target high-signal sections first**: Table of Contents, List of Figures/Tables, Abstract/Summary, key quantitative tables, and Synthesis/Conclusions chapters.

### Step 2: Plan a Concise Summary Structure
The goal is a **concise synthesis of key points**, not a verbatim transcription of the PDF:

- Aim for **12–20 slides** grouped into **4–5 top-level `# Section` dividers** (`{background-color="#e0f2fe"}`).
- Place a clickable `## Outline {#outline}` on Slide 2 whose `#anchor` links match every top-level `# Section` heading.
- Use `.compact-slide`, two-column `.columns` layouts, `.stat-card` callouts for headline metrics, compact Markdown tables for key comparisons, and Mermaid diagrams for conceptual feedback loops or architectures.

### Step 3: Capture and Crop Key Images from the PDF
Visual figures (maps, photographs, key plots, or diagrams) dramatically improve readability when cleanly extracted from the source PDF:

1. **Locate figure pages**: Search the extracted page-indexed text for `Fig.` or `Figure` captions to map each target figure to its exact PDF page number (accounting for front-matter offset between printed page numbers and PDF page indices).
2. **Render candidate pages to PNG**: Render only the selected pages at ~180–200 DPI (e.g., `scale = 2.5` in macOS `PDFKit`/`CoreGraphics`, `pdftoppm -png -r 200`, or Ghostscript) into a scratch directory.
3. **Inspect orientation and framing**: View each rendered page to check whether landscape figures were printed sideways (rotate 90° if needed) and identify tight bounding boxes that exclude running page headers, page numbers, wide margins, and printed book captions.
4. **Crop into `images/`**: Crop each figure cleanly into `<output-dir>/images/` using descriptive, ordered filenames (e.g., `fig01_<topic>.png`). On macOS, native `sips` handles batch pixel cropping cleanly:

```bash
sips --cropOffset <y> <x> --cropToHeightWidth <height> <width> \
  scratch/page_<N>.png --out <output-dir>/images/fig<NN>_<slug>.png
```

5. **Verify cropped PNGs**: Visually inspect every cropped image to confirm no labels, legends, or borders were clipped.

### Step 4: Incorporate Images into the Quarto Deck
Reference cropped figures with relative paths inside two-column `.compact-slide` layouts, constraining image height so figures and captions never collide with the slide footer:

```markdown
## Section Slide Title {.compact-slide}

::: {.columns}
::: {.column width="52%"}
- Concise key point 1
- Concise key point 2
:::
::: {.column width="48%"}
![Concise figure caption (Author Year, Fig. N).](images/fig01_example.png){style="max-height: 430px; width: 100%; object-fit: contain; border-radius: 6px; border: 1px solid #cbd5e1;"}
:::
:::
```

- Use `max-height: 360px` to `450px` depending on whether text appears below the image in the same column.
- Add `background: #ffffff;` for line-art diagrams with transparent or light backgrounds so they sit cleanly on the slate slide canvas.

### Step 5: Render Standalone HTML and Verify Anchors
Copy `custom.scss` into `<output-dir>/` if not already present, configure the RevealJS YAML header (`embed-resources: true`, `history: false`, no chalkboard plugins), and render:

```bash
quarto render <output-dir>/<deck>.qmd
```

Verify:
- Exit code is `0` and `<deck>.html` is self-contained (all cropped PNGs are embedded).
- Every `#anchor` on Slide 2 (`#outline`) matches an `id="..."` attribute on a rendered `<section>` in `<deck>.html`.

### Step 6: Export to Landscape PDF and Visually Inspect
Export the rendered RevealJS HTML to a landscape PDF using headless Chrome with `?print-pdf` and a virtual time budget so RevealJS layouts and Mermaid diagrams finish rendering before print capture:

```bash
"/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" \
  --headless=new \
  --disable-gpu \
  --no-pdf-header-footer \
  --virtual-time-budget=10000 \
  --print-to-pdf="<abs-path>/<output-dir>/<deck>.pdf" \
  "file://<abs-path>/<output-dir>/<deck>.html?print-pdf"
```

Finally, visually inspect the resulting PDF pages to confirm:
- No vertical text overflow into the footer or slide number.
- All cropped images, legends, and captions are sharp and unclipped.
- Mermaid diagrams and tables fit within slide bounds.
