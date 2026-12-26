# Markdown

Public API: `Markdown`.

Source of truth: `framework/js/ui/Markdown.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Markdown with TeX math, such as an LLM reply, rendered as typed HTML.

It lexes with the app's vendored `marked` and typesets math with its vendored KaTeX; the `llms`
skill lists both files. Without `marked` the source shows as plain text with its line breaks;
without KaTeX each formula shows as its LaTeX source.

Math is `$…$` or `\(…\)` inline and `$$…$$` or `\[…\]` for display. A `$` before a space, or one
closing before a digit, stays text, so `R$ 10` and `$5 e $10` read as prices.

Every text is escaped and raw HTML shows as text. Links open only http(s) and mailto
destinations, http(s) in a new tab; images show as a link labelled with their alt text.

```scala
div(_class := "rounded-lg bg-muted px-4 py-3 text-body")(
  Markdown(message.content)
)
```
