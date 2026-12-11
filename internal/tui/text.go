package tui

import (
	"strings"

	"github.com/charmbracelet/x/ansi"
)

// Rect is an area of the screen, in cells.
type Rect struct{ X, Y, W, H int }

// Contains reports whether the cell at x, y is inside r.
func (r Rect) Contains(x, y int) bool {
	return x >= r.X && x < r.X+r.W && y >= r.Y && y < r.Y+r.H
}

// Fit shortens value to width cells, ending it with an ellipsis when it had
// to cut; a width below 1 leaves it whole.
func Fit(value string, width int) string {
	if width <= 0 || ansi.StringWidth(value) <= width {
		return value
	}
	if width == 1 {
		return "…"
	}
	return ansi.Truncate(value, width, "…")
}

// Pad fills line out to width cells, or cuts it to them, so nothing under
// it shows through a short line.
func Pad(line string, width int) string {
	if gap := width - ansi.StringWidth(line); gap > 0 {
		return line + strings.Repeat(" ", gap)
	}
	return ansi.Truncate(line, width, "")
}

// Splice replaces the w cells of line from column x with over. Resets on
// both sides keep the under line's styles from bleeding into over or past it.
func Splice(line, over string, x, w, width int) string {
	left := Pad(ansi.Truncate(line, x, ""), x)
	return left + "\x1b[m" + over + "\x1b[m" + ansi.Cut(line, x+w, width)
}

// Sanitize removes escape sequences and control characters other than newline
// and tab from text bound for the screen. It shares Stripper's state
// machine so an OSC (a window title, a hyperlink) is dropped whole rather than
// leaving its payload behind as text once the ESC is gone.
func Sanitize(s string) string {
	var strip Stripper
	return strip.Sanitize(s)
}
