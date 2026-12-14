package tui

import (
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/charmbracelet/x/ansi"
)

// Wrapper word-wraps plain (ANSI-free) text the way lipgloss.Wrap does with
// no breakpoints, but streams: Write can be called repeatedly with deltas and
// only the current trailing line is ever revised. That makes wrapping a growing
// live message linear in the deltas rather than O(message) per frame.
//
// The algorithm mirrors ansi.wrap's greedy behaviour: words are kept whole,
// over-long words are hard-wrapped, runs of spaces are held back so they are not
// emitted before a word that might still arrive, and a hyphen is a breakpoint.
type Wrapper struct {
	limit int

	lines []string // finished lines, never revised
	cur   []byte   // bytes of the current, still-growing line
	word  []byte   // pending word bytes
	space []byte   // pending spaces

	curWidth   int // written width of cur
	wordLen    int // word width excluding ANSI (plain, so == rune count)
	spaceWidth int
}

func NewWrapper(limit int) *Wrapper {
	if limit < 1 {
		limit = 1
	}
	return &Wrapper{limit: limit}
}

func (w *Wrapper) addSpace() {
	if len(w.space) == 0 {
		return
	}
	w.cur = append(w.cur, w.space...)
	w.curWidth += w.spaceWidth
	w.space = w.space[:0]
	w.spaceWidth = 0
}

func (w *Wrapper) addWord() {
	if len(w.word) == 0 {
		return
	}
	w.addSpace()
	w.curWidth += w.wordLen
	w.cur = append(w.cur, w.word...)
	w.word = w.word[:0]
	w.wordLen = 0
}

func (w *Wrapper) addNewline() {
	w.lines = append(w.lines, string(w.cur))
	w.cur = w.cur[:0]
	w.curWidth = 0
	w.space = w.space[:0]
	w.spaceWidth = 0
}

func (w *Wrapper) hardwrapIfNeeded() {
	if w.wordLen == w.limit {
		w.addWord()
	}
}

func (w *Wrapper) writeASCIIWordByte(b byte) {
	if w.curWidth == w.limit {
		w.addNewline()
	}
	w.word = append(w.word, b)
	w.wordLen++
	w.hardwrapIfNeeded()
	if w.curWidth+w.wordLen+w.spaceWidth > w.limit {
		w.addNewline()
	}
}

// writeASCIIWord appends a run of ASCII word bytes, using a bulk fast path when
// the run clearly fits without a wrap or hard-wrap boundary.
func (w *Wrapper) writeASCIIWord(run string) {
	if w.wordLen+len(run) <= w.limit && w.curWidth+w.wordLen+w.spaceWidth+len(run) <= w.limit {
		w.word = append(w.word, run...)
		w.wordLen += len(run)
		w.hardwrapIfNeeded()
		return
	}
	for i := 0; i < len(run); i++ {
		w.writeASCIIWordByte(run[i])
	}
}

func (w *Wrapper) writeSpace(b byte) {
	w.addWord()
	w.space = append(w.space, b)
	w.spaceWidth++
}

func (w *Wrapper) writeHyphen() {
	w.addSpace()
	if w.curWidth+w.wordLen >= w.limit {
		w.word = append(w.word, '-')
		w.wordLen++
		return
	}
	w.addWord()
	w.cur = append(w.cur, '-')
	w.curWidth++
}

func (w *Wrapper) writeNewline() {
	if w.wordLen == 0 {
		if w.curWidth+w.spaceWidth > w.limit {
			w.curWidth = 0
		} else {
			w.cur = append(w.cur, w.space...)
		}
		w.space = w.space[:0]
		w.spaceWidth = 0
	}
	w.addWord()
	w.addNewline()
}

func (w *Wrapper) writeCluster(cluster string, width int, isSpace bool) {
	if isSpace {
		w.addWord()
		w.space = append(w.space, cluster...)
		w.spaceWidth += width
		return
	}
	if w.wordLen+width > w.limit {
		w.addWord()
	}
	w.word = append(w.word, cluster...)
	w.wordLen += width
	if w.curWidth+w.wordLen+w.spaceWidth > w.limit {
		w.addNewline()
	}
	w.hardwrapIfNeeded()
}

// Write feeds text into the wrapper.
func (w *Wrapper) Write(s string) {
	i := 0
	for i < len(s) {
		b := s[i]
		if b < utf8.RuneSelf {
			switch {
			case b == '\n':
				w.writeNewline()
				i++
			case b == ' ' || (b >= '\t' && b <= '\r'):
				w.writeSpace(b)
				i++
			case b == '-':
				w.writeHyphen()
				i++
			default:
				j := i
				for j < len(s) && isASCIIWordByte(s[j]) {
					j++
				}
				if j == i {
					// Control or other ASCII byte: treat as a word byte.
					w.writeASCIIWordByte(b)
					i++
				} else {
					w.writeASCIIWord(s[i:j])
					i = j
				}
			}
			continue
		}
		cluster, width := ansi.FirstGraphemeCluster(s[i:], ansi.GraphemeWidth)
		if cluster == "" {
			break
		}
		i += len(cluster)
		r, _ := utf8.DecodeRuneInString(cluster)
		w.writeCluster(cluster, width, unicode.IsSpace(r) && r != '\u00a0')
	}
}

func isASCIIWordByte(b byte) bool {
	return b > ' ' && b < 0x7f && b != '-'
}

// Lines finishes wrapping and returns the display lines.
func (w *Wrapper) Lines() []string {
	if w.wordLen == 0 {
		if w.curWidth+w.spaceWidth > w.limit {
			w.curWidth = 0
		} else {
			w.cur = append(w.cur, w.space...)
		}
		w.space = w.space[:0]
		w.spaceWidth = 0
	}
	w.addWord()
	w.lines = append(w.lines, string(w.cur))
	return w.lines
}

// Finalized returns the lines that can no longer change as more text is written.
// The returned slice is append-only across Write calls.
func (w *Wrapper) Finalized() []string {
	return w.lines
}

// Current returns the still-growing line, including the pending word and spaces
// that have not yet been committed to it.
func (w *Wrapper) Current() string {
	if len(w.space) == 0 && len(w.word) == 0 {
		return string(w.cur)
	}
	b := make([]byte, 0, len(w.cur)+len(w.space)+len(w.word))
	b = append(b, w.cur...)
	b = append(b, w.space...)
	b = append(b, w.word...)
	return string(b)
}

// WrapPlain wraps plain text to limit columns.
// tabWidth is how many columns apart tab stops are, as in markdown code.
const tabWidth = 4

// ExpandTabs turns each tab into spaces up to the next tab stop, counting
// columns from the start of its line. lipgloss paints a tab as spaces but
// measures it as nothing, so text measured for a slab has its tabs expanded
// first, or a tabbed line runs past the slab's edge.
func ExpandTabs(s string) string {
	if !strings.Contains(s, "\t") {
		return s
	}
	var b strings.Builder
	col := 0
	for len(s) > 0 {
		i := strings.IndexAny(s, "\t\n")
		if i < 0 {
			b.WriteString(s)
			break
		}
		b.WriteString(s[:i])
		col += ansi.StringWidth(s[:i])
		if s[i] == '\n' {
			b.WriteByte('\n')
			col = 0
		} else {
			spaces := tabWidth - col%tabWidth
			b.WriteString(strings.Repeat(" ", spaces))
			col += spaces
		}
		s = s[i+1:]
	}
	return b.String()
}

func WrapPlain(s string, limit int) []string {
	w := NewWrapper(limit)
	w.Write(s)
	return w.Lines()
}

// Stripper removes ANSI escape sequences (CSI, OSC, two-byte escapes) and
// C0 control bytes other than \n, \r, and \t from a stream of deltas.
// Wrapper parses those bytes as printable word text and would split an
// escape mid-sequence, so a stream bound for one goes through a Stripper
// first.
//
// Sequences are dropped by state rather than by buffering, so one that is
// split across deltas is still removed whole: the machine stays in its
// sequence state, emitting nothing, until a terminating byte arrives.
type Stripper struct {
	state uint8
}

const (
	stripGround    = iota // plain text
	stripEsc              // saw ESC; sequence bytes follow
	stripCSI              // inside CSI; consume through the final byte 0x40-0x7e
	stripOSC              // inside OSC; consume through BEL or ST (ESC \)
	stripOSCESC           // inside OSC; saw the ESC of an ST terminator
	stripString           // inside DCS/SOS/PM/APC; consume through ST (ESC \)
	stripStringESC        // inside DCS/SOS/PM/APC; saw the ESC of an ST terminator
	stripC1               // saw UTF-8 lead 0xC2; drop if followed by 0x80-0x9F
)

// Strip returns text with escapes, C1 controls, and control bytes removed
// (preserving newline, carriage return, and tab). The result may be shorter
// than expected when text ends inside a sequence; the rest of that sequence is
// dropped when it arrives in a later delta.
func (s *Stripper) Strip(text string) string {
	if s.state == stripGround {
		i := 0
		for i < len(text) {
			b := text[i]
			if b == 0x1b || b == 0x7f || b == 0xc2 || (b < 0x20 && b != '\n' && b != '\r' && b != '\t') {
				break
			}
			i++
		}
		if i == len(text) {
			return text
		}
	}
	var out strings.Builder
	out.Grow(len(text) + 16)
	for i := 0; i < len(text); i++ {
		b := text[i]
		if s.state == stripC1 {
			s.state = stripGround
			if b >= 0x80 && b <= 0x9f {
				// C1 control U+0080-U+009F (such as U+009B, 8-bit CSI): drop.
				continue
			}
			// Not a C1 control; restore the deferred 0xC2 lead byte and
			// process b in ground state.
			out.WriteByte(0xc2)
		}
		switch s.state {
		case stripGround:
			switch {
			case b == 0x1b:
				s.state = stripEsc
			case b == 0xc2:
				s.state = stripC1
			case b == '\n' || b == '\r' || b == '\t':
				out.WriteByte(b)
			case b < 0x20 || b == 0x7f:
				// other control byte: drop
			default:
				out.WriteByte(b)
			}
		case stripEsc:
			switch {
			case b == '[':
				s.state = stripCSI
			case b == ']':
				s.state = stripOSC
			case b == 'P' || b == 'X' || b == '^' || b == '_':
				s.state = stripString
			case b >= 0x20 && b <= 0x2f:
				// intermediate byte (as in ESC ( B): stay in the escape
			default:
				s.state = stripGround // two-byte escape finished
			}
		case stripCSI:
			if b >= 0x40 && b <= 0x7e {
				s.state = stripGround
			}
		case stripOSC:
			switch b {
			case 0x07:
				s.state = stripGround
			case 0x1b:
				s.state = stripOSCESC
			}
		case stripOSCESC:
			// ST is ESC \. Anything else after ESC inside an OSC is invalid;
			// consume the byte and resume ground either way.
			s.state = stripGround
		case stripString:
			if b == 0x1b {
				s.state = stripStringESC
			}
		case stripStringESC:
			if b == '\\' {
				s.state = stripGround
			} else if b != 0x1b {
				s.state = stripString
			}
		}
	}
	return out.String()
}

// Sanitize strips escapes, C1 controls, and carriage returns while keeping
// Stripper's state across deltas.
func (s *Stripper) Sanitize(text string) string {
	return strings.ReplaceAll(s.Strip(text), "\r", "")
}
