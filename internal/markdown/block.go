package markdown

import (
	"bytes"
	"fmt"
	"math"
	"strings"

	"github.com/yuin/goldmark/ast"
	extast "github.com/yuin/goldmark/extension/ast"
	"github.com/yuin/goldmark/text"
)

// block is one closed markdown block: its display lines and the byte offset
// just past it in the full document.
type block struct {
	lines []Line
	end   int // offset just past the block in the document
}

// blockRenderer turns goldmark block nodes into wrapped display lines.
type blockRenderer struct {
	theme Theme
	width int
	buf   []byte
	// sourceMap fills in each line's Runs.
	sourceMap bool
}

// unwrapped is the width of a renderer that does not wrap: wider than any
// line, and small enough that the width arithmetic cannot overflow.
const unwrapped = math.MaxInt32

// unwrappedRuleWidth is how long a thematic break draws when lines are not
// wrapped. There is no width for it to span, so it takes a fixed length short
// enough to fit a narrow terminal.
const unwrappedRuleWidth = 40

// newBlockRenderer builds a renderer that wraps at width, or not at all when
// width is below 1.
func newBlockRenderer(theme Theme, width int) *blockRenderer {
	if width < 1 {
		width = unwrapped
	}
	return &blockRenderer{theme: theme, width: width}
}

// indented returns a copy of the renderer whose wrapping width is reduced by
// the given number of columns. It is used for content that will have prefix
// columns added after wrapping (a list marker, a blockquote bar), so the
// prefixed line still fits the renderer's width instead of overflowing. An
// unwrapped renderer stays unwrapped.
func (r *blockRenderer) indented(by int) *blockRenderer {
	c := *r
	if r.width != unwrapped {
		c.width = max(1, r.width-by)
	}
	return &c
}

// subtreeStop returns the largest segment stop in the node's subtree, or -1
// when the subtree carries no segments (e.g. ThematicBreak, List).
func subtreeStop(n ast.Node) int {
	best := -1
	var walk func(n ast.Node)
	walk = func(n ast.Node) {
		if n.Type() == ast.TypeBlock {
			if segs := n.Lines(); segs.Len() > 0 {
				if s := segs.At(segs.Len() - 1).Stop; s > best {
					best = s
				}
			}
		}
		for c := n.FirstChild(); c != nil; c = c.NextSibling() {
			walk(c)
		}
	}
	walk(n)
	return best
}

// subtreeStart returns the smallest segment start in the node's subtree, or -1
// when the subtree carries no segments.
func subtreeStart(n ast.Node) int {
	best := -1
	var walk func(n ast.Node)
	walk = func(n ast.Node) {
		if n.Type() == ast.TypeBlock {
			if segs := n.Lines(); segs.Len() > 0 {
				if s := segs.At(0).Start; best < 0 || s < best {
					best = s
				}
			}
		}
		for c := n.FirstChild(); c != nil; c = c.NextSibling() {
			walk(c)
		}
	}
	walk(n)
	return best
}

// lineStartBefore returns the offset of the line start at or before off, so a
// freeze boundary never lands mid-line. A subtree's first content segment can
// sit after a prefix like "> " or "- "; resuming the parse from that content
// offset would lose the marker and re-parse a different tree (a blockquote
// would come back as a plain paragraph). Boundaries must point at line starts.
func lineStartBefore(source []byte, off int) int {
	if off > len(source) {
		off = len(source)
	}
	if i := bytes.LastIndexByte(source[:off], '\n'); i >= 0 {
		return i + 1
	}
	return 0
}

// blankAfterFirstLine reports whether every line of gap after its first is
// empty or whitespace.
func blankAfterFirstLine(gap []byte) bool {
	_, rest, _ := bytes.Cut(gap, []byte("\n"))
	return len(bytes.Trim(rest, " \t\n")) == 0
}

// fenceCloserLine reports whether line is a fenced-code closer: up to three
// leading spaces, a run of at least three backticks or tildes (of one kind),
// and optional trailing whitespace up to EOL.
func fenceCloserLine(line []byte) bool {
	i := 0
	for i < 3 && i < len(line) && line[i] == ' ' {
		i++
	}
	if i >= len(line) || (line[i] != '`' && line[i] != '~') {
		return false
	}
	marker := line[i]
	n := 0
	for i < len(line) && line[i] == marker {
		i++
		n++
	}
	if n < 3 {
		return false
	}
	for ; i < len(line); i++ {
		if line[i] != ' ' && line[i] != '\t' && line[i] != '\n' && line[i] != '\r' {
			return false
		}
	}
	return true
}

// opensNewBlock reports whether the line at off begins with a marker that
// cannot be swallowed by a container spanning the boundary: ATX heading,
// thematic break, fence, or blockquote marker. List markers and indented
// text are deliberately excluded — they can continue a list (or indented
// code) from *before* the boundary, so a boundary followed by such a line
// must stay put (see blankSafeBoundary).
func opensNewBlock(line []byte) bool {
	i := 0
	for i < 3 && i < len(line) && line[i] == ' ' {
		i++
	}
	if i >= len(line) {
		return false
	}
	switch line[i] {
	case '#', '>':
		return true
	case '`', '~':
		// A fence opener is a run of at least three matching marker chars.
		// A shorter run ("``g") is paragraph text that may still grow into
		// an opener, so it must not close anything yet.
		n := 0
		for j := i; j < len(line) && line[j] == line[i]; j++ {
			n++
		}
		return n >= 3
	case '-', '*', '_':
		// Distinguish thematic break ("- - -", "***", "___") from a list
		// marker: a thematic break is three or more of the same char with
		// only spaces between. List items cannot close a preceding block.
		n := 0
		for j := i; j < len(line); j++ {
			if line[j] == '\n' || line[j] == '\r' {
				break
			}
			if line[j] == line[i] {
				n++
			} else if line[j] != ' ' && line[j] != '\t' {
				return false // list item text
			}
		}
		return n >= 3
	}
	return false
}

// blankSafeBoundary reports whether the blank line at off (source[off] is
// inside a blank run) is a safe freeze boundary after a block of kind prev:
// the next non-blank line must not be able to continue that block. Lists
// merge across blanks when a same-marker item follows, and indented code
// merges with a following indented line — freezing either would re-parse the
// tail into a different shape (a tight list losing its loose blank). Hard
// openers (heading, rule, fence, quote marker) can never continue an
// earlier block, so they close it safely.
func blankSafeBoundary(source []byte, off int, prev ast.NodeKind) bool {
	i := off
	for i < len(source) {
		j := i
		for j < len(source) && (source[j] == ' ' || source[j] == '\t' || source[j] == '\r') {
			j++
		}
		if j >= len(source) {
			return false // EOF in a blank line: tail still open
		}
		if source[j] == '\n' {
			i = j + 1
			continue
		}
		// Keep leading indentation on line so opensNewBlock, listMarkerAt, and
		// indentedLine can distinguish 0-3 space openers from 4+ space indented
		// continuations.
		line := source[i:]
		if nl := bytes.IndexByte(line, '\n'); nl >= 0 {
			line = line[:nl]
		}
		line = bytes.TrimSuffix(line, []byte("\r"))
		if opensNewBlock(line) {
			return true
		}
		switch prev {
		case ast.KindList:
			// A list marker, a marker prefix (a bare digit run or bullet
			// char the next delta can complete), or an indented line may
			// continue the list; unindented prose cannot.
			return !listMarkerAt(line) && !listMarkerPrefixAt(line) && !indentedLine(line)
		case ast.KindCodeBlock:
			// An indented line continues indented code; nothing else can.
			return !indentedLine(line)
		default:
			// Paragraphs, quotes, fences, headings, HTML: nothing crosses
			// a blank line into them.
			return true
		}
	}
	return false
}

// listMarkerAt reports whether the line begins with a bullet or ordered
// list marker (up to three leading spaces).
func listMarkerAt(line []byte) bool {
	i := 0
	for i < 3 && i < len(line) && line[i] == ' ' {
		i++
	}
	if i >= len(line) {
		return false
	}
	switch line[i] {
	case '-', '*', '+':
		return i+1 >= len(line) || line[i+1] == ' ' || line[i+1] == '\t' || line[i+1] == '\n'
	case '0', '1', '2', '3', '4', '5', '6', '7', '8', '9':
		j := i
		for j < len(line) && line[j] >= '0' && line[j] <= '9' {
			j++
		}
		return j > i && j < len(line) && (line[j] == '.' || line[j] == ')')
	}
	return false
}

// listMarkerPrefixAt reports whether the line could still become a list
// marker: it starts (after spaces) with a bullet char or a digit run that
// has not yet grown a delimiter and content. A stream stopping mid-marker
// ("1", "12", "1.") leaves exactly this shape, and the next delta can
// complete it into an item that continues the list — so a boundary followed
// by such a line must stay put.
func listMarkerPrefixAt(line []byte) bool {
	i := 0
	for i < 3 && i < len(line) && line[i] == ' ' {
		i++
	}
	if i >= len(line) {
		return false
	}
	switch line[i] {
	case '-', '*', '+':
		// A bare bullet char may grow "- text"; a marker with anything
		// after it is complete (listMarkerAt already covers that).
		return i+1 >= len(line)
	case '0', '1', '2', '3', '4', '5', '6', '7', '8', '9':
		// A bare digit run (or digits + '.'/')' at end of line) may still
		// grow into an ordered list item; prose like "2026 was..." cannot.
		j := i
		for j < len(line) && line[j] >= '0' && line[j] <= '9' {
			j++
		}
		if j == len(line) {
			return true
		}
		return j+1 == len(line) && (line[j] == '.' || line[j] == ')')
	}
	return false
}

// indentedLine reports whether the line starts with four spaces or a tab
// (indented-code territory).
func indentedLine(line []byte) bool {
	n := 0
	for _, b := range line {
		if b == '\t' {
			return true
		}
		if b != ' ' {
			break
		}
		n++
		if n >= 4 {
			return true
		}
	}
	return false
}

// renderClosed walks node's children and renders the provably closed ones.
//
// A block is closed when a later sibling block begins after it (the next
// known segment start marks the boundary past the blank separators), or, for a
// paragraph, quote, or table, when it is the final block and the source ends
// with a blank line. Headings and thematic breaks close after a single
// trailing newline: no following line can join them. Everything else stays
// open at EOF so list items, indented code, and fence closings can still
// arrive in later deltas.
//
// This is the equivalent of omp's stableBlockBoundary: the freeze boundary
// only ever sits where a blank line (or a structurally closed line) ends.
func (r *blockRenderer) renderClosed(node ast.Node, source []byte) []block {
	return r.renderChildren(node, source, true)
}

// renderAll renders every child block, including a trailing open one. Used by
// the from-scratch renderer and the live tail, where the open block's current
// lines must be visible (and must match what freezing it later produces).
func (r *blockRenderer) renderAll(node ast.Node, source []byte) []block {
	return r.renderChildren(node, source, false)
}

func (r *blockRenderer) renderChildren(node ast.Node, source []byte, freezeOnly bool) []block {
	var children []ast.Node
	for c := node.FirstChild(); c != nil; c = c.NextSibling() {
		children = append(children, c)
	}
	if len(children) == 0 {
		return nil
	}

	// starts[i] is the first source offset of child i's subtree (-1: none).
	starts := make([]int, len(children))
	for i, c := range children {
		starts[i] = subtreeStart(c)
	}

	blocks := make([]block, 0, len(children))
	for i, c := range children {
		var end int
		closed := false
		switch {
		case i+1 < len(children) && starts[i+1] >= 0:
			// The next sibling's first segment marks the boundary past this
			// block's trailing blank line, snapped to a line start. (An
			// unclosed fence consumes all remaining lines, so any following
			// sibling implies this block is closed.)
			nextStart := starts[i+1]
			if children[i+1].Kind() == ast.KindFencedCodeBlock && nextStart > 0 {
				// A fence's opener line (```lang) sits above its first
				// content line; the boundary must include that opener in the
				// tail so the fence re-opens on re-parse. Every other block
				// kind's first segment shares the line its syntax starts on
				// ("> text", "- text", plain prose).
				nextStart = lineStartBefore(source, nextStart-1)
			}
			end, closed = lineStartBefore(source, nextStart), true
			// The boundary must sit directly after this block's own source
			// plus blank separators. A larger gap with text in it means the
			// next sibling's segment start hides earlier opener lines — e.g.
			// "- \n\n  - a" is one list whose empty first item "- " has no
			// content segment, so the list's real start is its marker line,
			// not "a". Freezing past those lines would orphan them into the
			// tail, where they re-parse as a different tree. A run of blank
			// lines hides nothing, and kon run's output has one wherever a
			// message ending in a blank line meets its own separator.
			if stop := subtreeStop(c); stop >= 0 {
				lastLine := lineStartBefore(source, stop)
				if end > lastLine {
					gap := source[lastLine:end]
					blankLines := bytes.Count(gap, []byte("\n")) - 1
					if blankLines > 1 && !blankAfterFirstLine(gap) {
						end, closed = 0, false
					}
				}
			}
			// What follows must also be unable to continue a container
			// across the boundary (a same-marker list item would flip
			// tight→loose; an indented line may continue indented code).
			if closed && !blankSafeBoundary(source, end, c.Kind()) {
				end, closed = 0, false
			}
		case i+1 == len(children):
			// Last child: closed only when the source is blank-line
			// terminated, or the block is structurally line-closed.
			switch {
			case c.Kind() == ast.KindHeading, c.Kind() == ast.KindThematicBreak:
				closed = len(source) > 0 && source[len(source)-1] == '\n'
			case c.Kind() == ast.KindFencedCodeBlock:
				// A fence continues across blank lines until its closing
				// marker, so a blank line does not close it. goldmark's
				// segments never include the closer line, so a fence whose
				// closer has arrived still shows stop < len(source); test
				// for the closer directly: the line at the last content
				// stop must be a complete fence-marker run of 3+ matching
				// chars (a partial closer "``g" is not — it may still be
				// paragraph text). Freezing at stop alone would orphan the
				// closer into the tail, where it re-opens a phantom fence
				// that swallows everything after it. Without the trailing
				// newline the closer line itself may still grow ("``" →
				// "```"), so the fence stays open until that newline too.
				if stop := subtreeStop(c); stop >= 0 {
					closerAt := lineStartBefore(source, stop)
					if nl := bytes.IndexByte(source[closerAt:], '\n'); nl >= 0 {
						if fenceCloserLine(source[closerAt : closerAt+nl]) {
							closed = true
							end = closerAt + nl + 1
						}
					}
				}
			case c.Kind() == ast.KindHTMLBlock:
				// An HTML block freezes only with a closure line: type-1
				// blocks (script, pre, style, textarea) span blank lines
				// until their closing tag, and goldmark exports no type
				// discriminator, so unclosed blocks stay open regardless
				// of kind. Closing on a blank would split a spanning
				// script block and re-parse its tail as markdown.
				if h, ok := c.(*ast.HTMLBlock); ok && h.HasClosure() {
					closed = true
					end = lineStartBefore(source, h.ClosureLine.Stop)
				}
			case c.Kind() == ast.KindParagraph, c.Kind() == ast.KindBlockquote, c.Kind() == extast.KindTable:
				// Nothing continues these across a blank line, so the blank
				// line closes them without waiting for the next block. A
				// reply piped into kon md then shows a message that ends in
				// a blank line before the tool calls that follow it.
				closed = bytes.HasSuffix(source, []byte("\n\n"))
			default:
				// A blank line closes a block only if what follows cannot
				// continue it: lists and indented code merge across blanks
				// (a later same-marker item would flip tight→loose), so the
				// next non-blank line must be unable to continue this kind.
				closed = bytes.HasSuffix(source, []byte("\n\n")) &&
					blankSafeBoundary(source, len(source), c.Kind())
			}
			if closed && end == 0 {
				end = len(source)
			}
			if !closed && !freezeOnly {
				end = len(source)
			}
		default:
			// The next sibling exists but its start is unknown (e.g. a fence
			// that just opened and has no content segments yet). This block
			// cannot be placed: freezing at len(source) would swallow the
			// sibling's source range.
			closed = false
		}
		if !closed {
			if freezeOnly {
				break // nothing past an open block can be frozen
			}
			end = len(source)
		}
		blocks = append(blocks, r.renderBlock(c, source, end))
	}
	return blocks
}

func (r *blockRenderer) renderBlock(n ast.Node, source []byte, end int) block {
	b := block{end: end}
	switch n.Kind() {
	case ast.KindHeading:
		b.lines = r.headingLines(n.(*ast.Heading), source)
	case ast.KindThematicBreak:
		width := r.width
		if width == unwrapped {
			width = unwrappedRuleWidth
		}
		b.lines = []Line{Plain(ruleLine(width))}
	case ast.KindFencedCodeBlock, ast.KindCodeBlock, ast.KindHTMLBlock:
		b.lines = r.codeLines(n.Lines(), source)
	case ast.KindBlockquote:
		// The gutter ("▏ ") sits before each inner line, so inner blocks
		// wrap two cells narrower.
		b.lines = quoteLines(r.indented(2).renderAll(n, source), r.theme)
	case ast.KindList:
		b.lines = r.listLines(n.(*ast.List), source)
	case extast.KindTable:
		b.lines = r.tableLines(n, source)
	case ast.KindParagraph, ast.KindTextBlock:
		b.lines = r.proseLines(n, source)
	default:
		b.lines = []Line{Plain("")}
	}
	b.lines = trimBlankEdges(b.lines)
	return b
}

// trimBlankEdges drops blank lines from the start and end of a block's lines.
// Blank separators between blocks belong to the joiner (appendBlocks), never to
// the block itself. Interior blanks (fence content, loose-list item gaps) are
// content and are kept. This canonicalization is also what makes streaming and
// from-scratch renders converge: the frozen source range of a block can end
// just before or just after its trailing blank line depending on when it
// froze, and the trim erases exactly that difference.
func trimBlankEdges(lines []Line) []Line {
	start, end := 0, len(lines)
	for start < end && strings.TrimSpace(lines[start].Text) == "" {
		start++
	}
	for end > start && strings.TrimSpace(lines[end-1].Text) == "" {
		end--
	}
	return lines[start:end]
}

// blockSeparatorLines is the blank-line padding inserted between adjacent
// markdown blocks, so the rendered message breathes: a blank line between
// paragraphs and around headings, lists, tables, quotes, code, and rules.
const blockSeparatorLines = 1

// appendBlocks concatenates rendered blocks onto lines, inserting
// blockSeparatorLines blank lines before each block that follows emitted
// output. It is the single place inter-block spacing is decided, used by every
// assembly path (Render, the frozen prefix, the live tail), so the streaming
// view stays byte-for-byte identical to a from-scratch render. Blank lines are
// pure output: they never re-enter the source, so freezing and boundaries are
// unaffected. A block that renders no lines collapses without leaving a
// separator behind.
func appendBlocks(lines []Line, blocks []block) []Line {
	for _, b := range blocks {
		if len(lines) > 0 && len(b.lines) > 0 {
			lines = append(lines, separatorLines()...)
		}
		lines = append(lines, b.lines...)
	}
	return lines
}

// separatorLines returns blockSeparatorLines blank display lines.
func separatorLines() []Line {
	return make([]Line, blockSeparatorLines)
}

// tableColumnSep is the number of blank cells between adjacent table columns.
const tableColumnSep = 2

// tablePad is the blank cells kept inside the tinted region on each side of the
// table: one before the first column and one after the last, so the row
// highlight has a little breathing room and reaches past the column edges.
const tablePad = 1

// tableCell is one cell's inline pieces, its natural display width, and its
// GFM alignment.
type tableCell struct {
	pieces []piece
	runs   []SourceRun
	width  int
	align  extast.Alignment
}

// tableRow is one parsed row: its cells and whether it is the header.
type tableRow struct {
	cells  []tableCell
	header bool
}

// tableLines renders a GFM table as aligned columns. Columns size to their
// widest cell when the whole table fits the renderer width; a wider table
// shrinks its widest columns so every row still fits (see tableWidths), and
// each cell's text wraps inside its column, so a wide table stays tabular
// instead of being truncated with an ellipsis. Cell content walks the same
// inline path as prose, so inline styles work in cells and text is unescaped
// identically.
//
// Presentation is left to the renderer: each cell is emitted as its own span.
// Every cell carries the StyleTableHeader token (header) or StyleTableRowAlt
// (even body rows), so a mapping layer can tint the tabular region; the plain
// inherent cell style rides on one span inside the cell so it is preserved.
// Column gaps and cell padding stay unstyled, so the mapping's background shows
// through the whole table width. One cell of padding sits inside the tinted
// region on each side (see tablePad) and the trailing pad is kept rather than
// trimmed, so the highlight is a rectangle that reaches both edges.
func (r *blockRenderer) tableLines(n ast.Node, source []byte) []Line {
	var rows []tableRow
	ncols := 0
	for row := n.FirstChild(); row != nil; row = row.NextSibling() {
		tr := tableRow{header: row.Kind() == extast.KindTableHeader}
		for cell := row.FirstChild(); cell != nil; cell = cell.NextSibling() {
			pieces, runs := r.inlinePieces(cell, source)
			align := extast.AlignNone
			if tc, ok := cell.(*extast.TableCell); ok {
				align = tc.Alignment
			}
			tr.cells = append(tr.cells, tableCell{pieces: pieces, runs: runs, width: piecesWidth(pieces), align: align})
		}
		if len(tr.cells) > ncols {
			ncols = len(tr.cells)
		}
		rows = append(rows, tr)
	}
	if ncols == 0 {
		return nil
	}
	// Aligning needs at least one cell per column plus the separators. Below
	// that the columns cannot exist; fall back to space-joined rows wrapped as
	// prose, so the every-line-fits-width invariant holds even there.
	if r.width < ncols+tableColumnSep*(ncols-1)+2*tablePad {
		return r.tableFlatLines(rows)
	}
	widths := r.tableWidths(rows, ncols)

	var out []Line
	bodyIndex := 0
	for _, row := range rows {
		// Split each cell into display lines at its column width, then stack:
		// the row is as tall as its tallest cell, shorter cells padding out.
		cellLines := make([][]Line, ncols)
		height := 1
		for j := range cellLines {
			if j < len(row.cells) && len(row.cells[j].pieces) > 0 {
				cellLines[j] = wrapPieces(row.cells[j].pieces, row.cells[j].runs, widths[j])
			} else {
				cellLines[j] = []Line{Plain("")}
			}
			if len(cellLines[j]) > height {
				height = len(cellLines[j])
			}
		}
		marker := r.tableMarker(row.header, bodyIndex)
		if !row.header {
			bodyIndex++
		}
		for li := 0; li < height; li++ {
			var text strings.Builder
			var spans []Styled
			var runs []SourceRun
			// The tinted region opens with tablePad cells before the first
			// column; its marker leads the spans so the tint covers them.
			text.WriteString(strings.Repeat(" ", tablePad))
			for j := 0; j < ncols; j++ {
				if j > 0 {
					text.WriteString(strings.Repeat(" ", tableColumnSep))
				}
				var cl Line
				if li < len(cellLines[j]) {
					cl = cellLines[j][li]
				}
				lead, trail := cellPadding(widths[j]-displayWidth(cl.Text), row.cellAlign(j))
				text.WriteString(strings.Repeat(" ", lead))
				runs = append(runs, shiftRuns(cl.Runs, text.Len())...)
				text.WriteString(cl.Text)
				spans = append(spans, cellSpans(marker, cl)...)
				text.WriteString(strings.Repeat(" ", trail))
			}
			// ...and closes with tablePad cells after the last column. The pad
			// is kept rather than right-trimmed so the tint reaches the table's
			// right edge.
			text.WriteString(strings.Repeat(" ", tablePad))
			out = append(out, Line{Text: text.String(), Spans: spans, Runs: runs})
		}
	}
	return out
}

// tableMarker returns the row's semantic marker style: the header token for the
// header row, the alternate-row token for even body rows, or StyleNone. The
// marker is a zero-width lead span carrying the row's background, so a caller
// can tint the row while cell text keeps its own style.
func (r *blockRenderer) tableMarker(header bool, bodyIndex int) Style {
	switch {
	case header:
		return r.theme.Resolve(StyleTableHeader)
	case bodyIndex%2 == 1:
		return r.theme.Resolve(StyleTableRowAlt)
	default:
		return StyleNone
	}
}

// cellSpans returns a cell's spans: a zero-width row-marker lead (so the row
// background extends over the cell), then the cell's own inline spans. When a
// row has a marker and the cell's first span is the plain inherent style, that
// span is dropped — the marker already carries the style, so the two would
// otherwise stack a background twice. A cell with no inline styling keeps a
// plain span so its text still paints over the row background.
func cellSpans(marker Style, cl Line) []Styled {
	var spans []Styled
	if marker != StyleNone {
		spans = append(spans, Styled{Style: marker})
	}
	switch {
	case len(cl.Spans) == 0:
		if cl.Text != "" {
			spans = append(spans, Styled{Text: cl.Text})
		}
	case marker != StyleNone && cl.Spans[0].Style == StyleNone && cl.Spans[0].Link == "":
		spans = append(spans, cl.Spans[1:]...)
	default:
		spans = append(spans, cl.Spans...)
	}
	return spans
}

// cellAlign returns column j's GFM alignment, defaulting to left for a missing
// cell or a table with no alignment markers.
func (row tableRow) cellAlign(j int) extast.Alignment {
	if j < len(row.cells) {
		return row.cells[j].align
	}
	return extast.AlignNone
}

// cellPadding splits pad blank cells into leading and trailing counts for the
// given alignment. A cell that wraps contributes no pad on the lines it fills.
func cellPadding(pad int, align extast.Alignment) (lead, trail int) {
	if pad <= 0 {
		return 0, 0
	}
	switch align {
	case extast.AlignRight:
		return pad, 0
	case extast.AlignCenter:
		return pad / 2, pad - pad/2
	default:
		return 0, pad
	}
}

// tableFlatLines renders a table too narrow to align as space-joined rows
// wrapped as prose, preserving the every-line-fits-width invariant. This is the
// pre-alignment behavior, kept only for widths below one cell per column.
func (r *blockRenderer) tableFlatLines(rows []tableRow) []Line {
	var out []Line
	for _, row := range rows {
		var pieces []piece
		var runs []SourceRun
		n := 0
		for j, c := range row.cells {
			if j > 0 {
				pieces = append(pieces, piece{text: "  "})
				n += 2
			}
			pieces = append(pieces, c.pieces...)
			runs = append(runs, shiftRuns(c.runs, n)...)
			for _, p := range c.pieces {
				n += len(p.text)
			}
		}
		lines := wrapPieces(pieces, runs, r.width)
		if row.header {
			style := r.theme.Resolve(StyleHeading)
			for k := range lines {
				lines[k].Spans = append([]Styled{{Text: "", Style: style}}, lines[k].Spans...)
			}
		}
		out = append(out, lines...)
	}
	return out
}

// tableWidths picks a display width for each column. When the table's natural
// widths (its widest cell per column) fit the renderer width, they are used
// as-is. Otherwise the excess is recovered by shrinking the widest columns
// first, one cell at a time (largest-remainder in reverse), so short columns
// keep their natural width and only wide ones wrap. The result always sums,
// with the separators, to at most the renderer width.
func (r *blockRenderer) tableWidths(rows []tableRow, ncols int) []int {
	widths := make([]int, ncols)
	for _, row := range rows {
		for j, c := range row.cells {
			if c.width > widths[j] {
				widths[j] = c.width
			}
		}
	}
	budget := r.width - tableColumnSep*(ncols-1) - 2*tablePad
	total := 0
	for _, w := range widths {
		total += w
	}
	for total > budget {
		// Shrink the currently widest column by one cell. Ties break on the
		// earlier column, so shrinkage is deterministic across renders.
		widest := 0
		for j := 1; j < ncols; j++ {
			if widths[j] > widths[widest] {
				widest = j
			}
		}
		if widths[widest] <= 1 {
			break // every column at one cell: cannot shrink further
		}
		widths[widest]--
		total--
	}
	return widths
}

// headingLines renders a heading's text through the inline walk (so emphasis,
// code, and entities inside a heading still work) and marks the whole line as
// a heading. The heading style is carried by a zero-width span at the line
// start rather than by re-styling every inline span: renderers apply the
// line's first span style to the fallback text, so the whole heading picks up
// the heading look while inline spans keep their own roles.
func (r *blockRenderer) headingLines(h *ast.Heading, source []byte) []Line {
	pieces, runs := r.inlinePieces(h, source)
	lines := wrapPieces(pieces, runs, r.width)
	if len(lines) == 0 {
		lines = []Line{Plain("")}
	}
	style := r.theme.Resolve(StyleHeading)
	for i := range lines {
		lines[i].Spans = append([]Styled{{Text: "", Style: style}}, lines[i].Spans...)
	}
	return lines
}

// proseLines renders a paragraph or text block's inline content with spans.
// Implemented in inline.go (wrapPieces over the inline walk).

func (r *blockRenderer) codeLines(segments *text.Segments, source []byte) []Line {
	style := r.theme.Resolve(StyleCodeBlock)
	var out []Line
	for i := 0; i < segments.Len(); i++ {
		seg := segments.At(i)
		r.buf = append(r.buf[:0], source[seg.Start:seg.Stop]...)
		if seg.Padding > 0 {
			r.buf = append(bytes.Repeat([]byte{' '}, seg.Padding), r.buf...)
		}
		content := strings.TrimSuffix(string(r.buf), "\n")
		at := 0 // where raw starts in content
		for _, raw := range strings.Split(content, "\n") {
			text, runs := r.expandTabs(raw, at, seg)
			// Code hard-wraps at the width rather than overflowing: a caller
			// painting a fixed-width slab would otherwise truncate the line
			// and silently drop code. Hard wrapping preserves the line's
			// characters (indentation, runs of spaces) exactly.
			out = append(out, hardWrapPieces(piece{text: text, style: style}, runs, r.width)...)
			at += len(raw) + 1
		}
	}
	return out
}

// codeTabWidth is how many columns apart the tab stops in code are.
const codeTabWidth = 4

// expandTabs returns a line of code with each tab expanded to spaces up to
// the next tab stop, and, when the renderer maps its source, runs mapping the
// line to the source. A tab has no width of its own to measure, and a
// terminal painter may draw it as any number of spaces, so code expands its
// tabs itself and every width measured is the width painted. raw starts at
// bytes into seg's content, which begins with seg.Padding spaces goldmark
// adds for a tab it split, and those have no source.
func (r *blockRenderer) expandTabs(raw string, at int, seg text.Segment) (string, []SourceRun) {
	var b strings.Builder
	var runs []SourceRun
	mapTo := func(from, to, width int) {
		if from = max(from, seg.Padding); r.sourceMap && from < to {
			n := to - from
			if width < 0 {
				width = n
			}
			runs = appendRun(runs, SourceRun{At: b.Len() - width, Len: width, Source: seg.Start + from - seg.Padding, SourceLen: n})
		}
	}
	col := 0
	for i := 0; i < len(raw); {
		tab := strings.IndexByte(raw[i:], '\t')
		if tab < 0 {
			tab = len(raw) - i
		}
		plain := raw[i : i+tab]
		b.WriteString(plain)
		mapTo(at+i, at+i+tab, -1)
		col += displayWidth(plain)
		i += tab
		if i < len(raw) {
			spaces := codeTabWidth - col%codeTabWidth
			b.WriteString(strings.Repeat(" ", spaces))
			mapTo(at+i, at+i+1, spaces)
			col += spaces
			i++
		}
	}
	return b.String(), runs
}

// taskCheckbox returns the "[ ]"/"[✓]" marker for a task-list item, or "" if
// the item is not a task item. The checkbox lives inside the item's first
// content block (TextBlock or Paragraph), so it is found by inspecting that
// block's first inline child.
func taskCheckbox(item ast.Node) string {
	for sub := item.FirstChild(); sub != nil; sub = sub.NextSibling() {
		if cb, ok := sub.(*extast.TaskCheckBox); ok {
			return checkboxMarker(cb)
		}
		if _, ok := sub.(*ast.TextBlock); ok {
			if cb, ok := sub.FirstChild().(*extast.TaskCheckBox); ok {
				return checkboxMarker(cb)
			}
		}
		if _, ok := sub.(*ast.Paragraph); ok {
			if cb, ok := sub.FirstChild().(*extast.TaskCheckBox); ok {
				return checkboxMarker(cb)
			}
		}
	}
	return ""
}

func checkboxMarker(cb *extast.TaskCheckBox) string {
	if cb.IsChecked {
		return "[✓] "
	}
	return "[ ] "
}

// listLines renders a list. Loose lists (blank line between items) put a blank
// line between items; tight lists do not. Item content recurses through
// renderBlocks so nested structures indent naturally.
func (r *blockRenderer) listLines(l *ast.List, source []byte) []Line {
	loose := !l.IsTight
	var out []Line
	number := l.Start
	for item := l.FirstChild(); item != nil; item = item.NextSibling() {
		marker := bulletMarker(l, number)
		number++
		// A task checkbox renders as a "[ ]"/"[✓]" marker at the start of
		// the item's first content line. GFM places the checkbox inside the
		// first content block (a TextBlock for a tight list, a Paragraph for
		// a loose one), not as a direct child of the item.
		checkbox := taskCheckbox(item)
		// The marker ("• ", "1. ") plus any checkbox sits before the content
		// on the first line, and the marker column alone indents continuation
		// lines, so content must wrap to a width reduced by the first line's
		// prefix to keep every emitted line within the renderer's width.
		firstPrefix := displayWidth(marker) + 1 + displayWidth(checkbox)
		contIndent := strings.Repeat(" ", displayWidth(marker)+1)
		content := r.indented(firstPrefix)
		// Nested lists render at the parent content width minus the two cells
		// their own indent adds, so nested lines stay within the width too.
		nested := r.indented(2)
		first := true
		for sub := item.FirstChild(); sub != nil; sub = sub.NextSibling() {
			if _, ok := sub.(*extast.TaskCheckBox); ok {
				continue
			}
			if sub.Kind() == ast.KindList {
				// Nested list: indent under the parent marker column.
				for _, nl := range nested.renderBlock(sub, source, 0).lines {
					out = append(out, Line{Text: "  " + nl.Text, Spans: nl.Spans, Runs: shiftRuns(nl.Runs, 2)})
				}
				first = false
				continue
			}
			for _, line := range content.renderBlock(sub, source, 0).lines {
				text := line.Text
				spans := cloneSpans(line.Spans)
				if first && checkbox != "" {
					text = checkbox + text
					spans = append([]Styled{{Text: checkbox, Style: r.theme.Resolve(StyleTask)}}, spans...)
				}
				if first {
					out = append(out, Line{
						Text:  marker + " " + text,
						Spans: append([]Styled{{Text: marker, Style: r.theme.Resolve(StyleListBullet)}}, spans...),
						// The marker, and any checkbox, now lead the text.
						Runs: shiftRuns(line.Runs, len(marker)+1+len(text)-len(line.Text)),
					})
					first = false
					continue
				}
				out = append(out, Line{
					Text:  contIndent + text,
					Spans: spans,
					Runs:  shiftRuns(line.Runs, len(contIndent)),
				})
			}
		}
		if loose && item.NextSibling() != nil {
			out = append(out, Plain(""))
		}
	}
	return out
}

func bulletMarker(l *ast.List, number int) string {
	if l.IsOrdered() {
		return fmt.Sprintf("%d.", number)
	}
	return "•"
}

func cloneSpans(spans []Styled) []Styled {
	if len(spans) == 0 {
		return nil
	}
	return append([]Styled(nil), spans...)
}

// quoteLines renders a blockquote's inner blocks with a gutter bar prefix,
// inserting a bar-only blank line between inner blocks so multi-paragraph
// quotes read with the same breathing room as top-level blocks.
func quoteLines(inner []block, theme Theme) []Line {
	bar := "▏"
	mark := theme.Resolve(StyleQuoteMark)
	var out []Line
	for _, blk := range inner {
		if len(out) > 0 && len(blk.lines) > 0 {
			for range blockSeparatorLines {
				out = append(out, Line{Text: bar, Spans: []Styled{{Text: bar, Style: mark}}})
			}
		}
		for _, line := range blk.lines {
			spans := append([]Styled{{Text: bar, Style: mark}}, cloneSpans(line.Spans)...)
			out = append(out, Line{Text: bar + " " + line.Text, Spans: spans, Runs: shiftRuns(line.Runs, len(bar)+1)})
		}
	}
	return out
}

// ruleLine builds a horizontal rule across width.
func ruleLine(width int) string {
	if width < 1 {
		width = 1
	}
	return strings.Repeat("─", width)
}
