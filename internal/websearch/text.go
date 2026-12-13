package websearch

import (
	"fmt"
	"html"
	"io"
	"strings"
	"time"
)

// maxSnippetBytes bounds one result's snippet. Some providers return whole
// passages, and a search is for choosing pages, which webfetch then reads.
const maxSnippetBytes = 500

// Write prints results for a model: a numbered title, then the URL, then the
// date and snippet when the provider gave them.
func Write(w io.Writer, results []Result) error {
	var out strings.Builder
	for i, result := range results {
		title := oneLine(result.Title)
		if title == "" {
			title = result.URL
		}
		fmt.Fprintf(&out, "%d. %s\n   %s\n", i+1, title, result.URL)
		detail := truncate(oneLine(result.Snippet), maxSnippetBytes)
		if result.Date != "" && detail != "" {
			detail = result.Date + " - " + detail
		} else if result.Date != "" {
			detail = result.Date
		}
		if detail != "" {
			out.WriteString("   " + detail + "\n")
		}
		if i < len(results)-1 {
			out.WriteString("\n")
		}
	}
	_, err := io.WriteString(w, strings.ToValidUTF8(out.String(), "�"))
	return err
}

// Plain turns a provider's HTML fragment into text: tags are dropped and
// entities decoded. A bare '<' that does not form a valid HTML tag or comment
// (such as "latency < 5ms" or "a<b, c>d") is kept as text rather than
// swallowing part of the snippet.
func Plain(fragment string) string {
	var out strings.Builder
	out.Grow(len(fragment))
	for i := 0; i < len(fragment); {
		if fragment[i] == '<' {
			if end := htmlTagEnd(fragment, i); end > i {
				i = end
				continue
			}
		}
		out.WriteByte(fragment[i])
		i++
	}
	return oneLine(html.UnescapeString(out.String()))
}

// htmlTagEnd returns the byte offset just past an HTML tag or comment starting
// at s[start] == '<', or -1 when s[start:] does not begin with valid tag syntax.
func htmlTagEnd(s string, start int) int {
	if strings.HasPrefix(s[start:], "<!--") {
		if end := strings.Index(s[start+4:], "-->"); end >= 0 {
			return start + 4 + end + 3
		}
		return -1
	}
	i := start + 1
	if i >= len(s) {
		return -1
	}
	closing := false
	if s[i] == '/' {
		closing = true
		i++
	}
	if i >= len(s) || !isASCIIAlpha(s[i]) {
		return -1
	}
	for i < len(s) && isTagNameChar(s[i]) {
		i++
	}
	if i >= len(s) {
		return -1
	}
	if closing {
		for i < len(s) && isASCIIWhitespace(s[i]) {
			i++
		}
		if i < len(s) && s[i] == '>' {
			return i + 1
		}
		return -1
	}
	// A start tag's name must end at '>', '/', or whitespace; punctuation like
	// ',' in "a<b, c>d" means '<' was a comparison operator, not markup.
	if s[i] != '>' && s[i] != '/' && !isASCIIWhitespace(s[i]) {
		return -1
	}
	var quote byte
	for ; i < len(s); i++ {
		c := s[i]
		if quote != 0 {
			if c == quote {
				quote = 0
			}
			continue
		}
		switch c {
		case '"', '\'':
			quote = c
		case '<':
			return -1
		case '>':
			return i + 1
		}
	}
	return -1
}

func isASCIIAlpha(b byte) bool {
	return (b >= 'a' && b <= 'z') || (b >= 'A' && b <= 'Z')
}

func isTagNameChar(b byte) bool {
	return isASCIIAlpha(b) || (b >= '0' && b <= '9') || b == '-' || b == ':'
}

func isASCIIWhitespace(b byte) bool {
	return b == ' ' || b == '\t' || b == '\n' || b == '\r'
}

// Day reduces a provider's timestamp to YYYY-MM-DD. It returns "" for
// anything that does not start with a date, such as "3 days ago".
func Day(timestamp string) string {
	timestamp = strings.TrimSpace(timestamp)
	if len(timestamp) < len(time.DateOnly) {
		return ""
	}
	day := timestamp[:len(time.DateOnly)]
	if _, err := time.Parse(time.DateOnly, day); err != nil {
		return ""
	}
	return day
}

func oneLine(text string) string {
	return strings.Join(strings.Fields(text), " ")
}

// truncate cuts text to at most limit bytes on a character boundary, marking
// the cut.
func truncate(text string, limit int) string {
	if len(text) <= limit {
		return text
	}
	cut := limit
	for cut > 0 && !isRuneStart(text[cut]) {
		cut--
	}
	return strings.TrimSpace(text[:cut]) + "…"
}

func isRuneStart(b byte) bool { return b&0xC0 != 0x80 }
