# Small formatting helpers for the generated results section.

fmt <- function(x, digits = 2) formatC(x, format = "f", digits = digits)

fmt_p <- function(p) ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3))

# "p < 0.001" or "p = 0.031" for use in sentences.
p_phrase <- function(p) ifelse(p < 0.001, "p < 0.001", paste("p =", fmt_p(p)))

replace_between_markers <- function(doc, new_lines,
                                    start = "<!-- results:start -->",
                                    end = "<!-- results:end -->") {
  i <- which(doc == start); j <- which(doc == end)
  if (length(i) != 1 || length(j) != 1 || j < i) stop("README must contain one pair of results markers")
  c(doc[seq_len(i)], new_lines, doc[j:length(doc)])
}
