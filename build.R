# Builds the pages of linnetlabs.org into docs/.
#
#   Rscript build.R <linnetIO source> [library where linnetIO is installed]
#
# The texts come from the four projects themselves: the guides, help pages and
# README of linnetIO, and the Markdown files of Concord and Squawkbox, which
# are expected next to this folder. Written for this site are only src/home.html,
# src/explorer.html, and src/plots.Rmd. Run examples and figures are kept in .cache/, so a
# second build is quick.

on_cran <- FALSE      # TRUE once install.packages("linnetIO") works
repo_public <- FALSE  # TRUE once github.com/BenWiseman/linnetIO is public

args <- commandArgs(TRUE)
site <- normalizePath(".")
io <- normalizePath(args[1L])
if (!is.na(args[2L])) .libPaths(c(normalizePath(args[2L]), .libPaths()))
concord <- normalizePath("../concord")
squawkbox <- normalizePath("../squawkbox")
out <- file.path(site, "docs")
cache <- file.path(site, ".cache")
stopifnot(file.exists("src/home.html"), file.exists(file.path(io, "DESCRIPTION")))
# local.R holds settings of the maintainer: skip_topics, text_changes, index_changes.
if (!file.exists("local.R")) stop("local.R is missing.")
source("local.R")
suppressPackageStartupMessages({ library(xml2); library(linnetIO) })

base <- "https://linnetlabs.org/"
linnet <- "https://withlinnet.com"

# ---- small helpers ----
text_of <- function(path) paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
attr_esc <- function(x) gsub("\"", "&quot;", esc(x), fixed = TRUE)
swap <- function(text, from, to) {
  n <- lengths(regmatches(text, gregexpr(from, text, fixed = TRUE)))
  if (n != 1L) stop("Expected this text once, found it ", n, " times: ", substr(from, 1L, 80L))
  sub(from, to, text, fixed = TRUE)
}
cut_between <- function(text, start, end, with = "") {
  i <- regexpr(start, text, fixed = TRUE)
  if (i < 0L) stop("Not found: ", start)
  if (!nzchar(end)) return(swap(text, start, with))
  rest <- substr(text, i, nchar(text))
  j <- regexpr(end, rest, fixed = TRUE)
  if (j < 0L) stop("Not found: ", end)
  paste0(substr(text, 1L, i - 1L), with, substr(rest, j + nchar(end), nchar(rest)))
}
png_size <- function(path) {
  b <- readBin(path, "raw", 24L)
  as.integer(c(sum(as.integer(b[17:20]) * 256^(3:0)), sum(as.integer(b[21:24]) * 256^(3:0))))
}
picture_size <- function(path) {
  if (grepl("[.]png$", path)) return(png_size(path))
  sizes <- jsonlite::fromJSON("data/pictures.json")
  as.integer(sizes[[basename(path)]])
}
pandoc <- function(text, from = "gfm", extra = character(), dir = tempdir()) {
  src <- tempfile(fileext = ".md"); res <- tempfile(fileext = ".html")
  writeLines(enc2utf8(text), src, useBytes = TRUE)
  rmarkdown::pandoc_convert(src, to = "html5", from = from, output = res, wd = dir, options = c("--wrap=none", extra))
  text_of(res)
}
inner <- function(node) paste(vapply(xml_contents(node), function(n) as.character(n, options = "as_html"), ""), collapse = "")
parse_body <- function(html) xml_find_first(read_html(paste0("<html><head><meta charset=\"utf-8\"></head><body>", html, "</body></html>"), encoding = "UTF-8"), "//body")
fragment <- function(html) xml_contents(parse_body(html))

# ---- the frame of every page ----
tools_of_site <- list(
  explorer = list(name = "Linnet Explorer", short = "Explorer"),
  linnetio = list(name = "linnetIO", short = "linnetIO"),
  concord = list(name = "Concord", short = "Concord"),
  squawkbox = list(name = "Squawkbox", short = "Squawkbox")
)
arrow <- "<svg viewBox=\"0 0 10 10\" aria-hidden=\"true\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"1.4\"><path d=\"M2 8 8 2M3 2h5v5\"/></svg>"
menu <- list()   # tool -> list of c(path, title, group)
pages <- list()  # every page, written at the end when all links are known

up <- function(path) strrep("../", lengths(regmatches(path, gregexpr("/", path, fixed = TRUE))))
link_to <- function(target, from) {
  to <- paste0(up(from), sub("(^|/)index[.]html$", "\\1", target))
  if (nzchar(to)) to else "./"
}
add_page <- function(path, title, body, about, tool = NULL, sections = TRUE, name = NULL) {
  pages[[path]] <<- list(path = path, title = title, body = body, about = about, tool = tool, sections = sections, name = name)
}
side_menu <- function(p) {
  if (is.null(p$tool)) return("")
  rows <- menu[[p$tool]]
  here <- if (startsWith(p$path, "linnetio/reference/")) "linnetio/reference/index.html" else p$path
  item <- function(r) {
    now <- identical(r[1L], here)
    kids <- ""
    if (now && p$sections) {
      h <- xml_find_all(parse_body(p$body), "//h2[@id]")
      if (length(h) > 1L) kids <- paste0("<ul>", paste0("<li><a href=\"#", xml_attr(h, "id"), "\">", esc(xml_text(h)), "</a></li>", collapse = ""), "</ul>")
    }
    href <- if (grepl("^https?:", r[1L])) r[1L] else link_to(r[1L], p$path)
    paste0("<li><a href=\"", href, "\"", if (now) if (identical(here, p$path)) " aria-current=\"page\"" else " aria-current=\"true\"", ">", esc(r[2L]), "</a>", kids, "</li>")
  }
  paste0("<details class=\"side\" open><summary>", tools_of_site[[p$tool]]$name, ": contents</summary><nav aria-label=\"", tools_of_site[[p$tool]]$name, "\"><ul>",
    paste(vapply(rows, item, ""), collapse = ""), "</ul></nav></details>\n<script>if (matchMedia(\"(max-width: 56rem)\").matches) document.currentScript.previousElementSibling.open = false</script>\n")
}
frame <- function(p) {
  root <- if (identical(p$path, "404.html")) "/" else if (nzchar(up(p$path))) up(p$path) else "./"
  url <- paste0(base, sub("(^|/)index[.]html$", "\\1", p$path))
  home <- identical(p$path, "index.html")
  title <- if (home) "Linnet Labs: open-source tools" else paste0(if (is.null(p$name)) p$title else p$name, " | ", if (is.null(p$tool)) "Linnet Labs" else if (identical(p$title, tools_of_site[[p$tool]]$name)) "Linnet Labs" else paste0(tools_of_site[[p$tool]]$name, ", Linnet Labs"))
  nav <- paste0("<a href=\"", root, names(tools_of_site), "/\"", ifelse(names(tools_of_site) == if (is.null(p$tool)) "" else p$tool, " aria-current=\"true\"", ""), ">", vapply(tools_of_site, `[[`, "", "short"), "</a>", collapse = "\n")
  body <- if (is.null(p$tool)) paste0("<main id=\"main\">\n", p$body, "\n</main>") else paste0("<div class=\"in doc\">\n<div>", side_menu(p), "</div>\n<main id=\"main\">\n", p$body, "\n</main>\n</div>")
  paste0("<!doctype html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n<title>", esc(title), "</title>\n",
    "<meta name=\"description\" content=\"", attr_esc(p$about), "\">\n",
    if (identical(p$path, "404.html")) "<meta name=\"robots\" content=\"noindex\">\n" else paste0("<link rel=\"canonical\" href=\"", url, "\">\n<meta property=\"og:url\" content=\"", url, "\">\n"),
    "<meta property=\"og:type\" content=\"website\">\n<meta property=\"og:site_name\" content=\"Linnet Labs\">\n<meta property=\"og:title\" content=\"", attr_esc(title), "\">\n<meta property=\"og:description\" content=\"", attr_esc(p$about), "\">\n<meta property=\"og:image\" content=\"", base, "assets/card.png\">\n<meta name=\"twitter:card\" content=\"summary_large_image\">\n",
    "<meta name=\"theme-color\" content=\"#fffaf2\" media=\"(prefers-color-scheme: light)\">\n<meta name=\"theme-color\" content=\"#1e1f23\" media=\"(prefers-color-scheme: dark)\">\n",
    "<link rel=\"icon\" href=\"", root, "assets/icon.svg\" type=\"image/svg+xml\">\n<link rel=\"stylesheet\" href=\"", root, "assets/site.css\">\n<script src=\"", root, "assets/site.js\" defer></script>\n</head>\n<body>\n",
    "<a class=\"skip\" href=\"#main\">Skip to the text</a>\n<header class=\"top\"><div class=\"in\">\n<a class=\"brand\" href=\"", root, "\"><img src=\"", root, "assets/icon.svg\" width=\"34\" height=\"34\" alt=\"\">Linnet Labs</a>\n<nav aria-label=\"Tools\">\n", nav, "\n</nav>\n<a class=\"out\" href=\"", linnet, "\">withlinnet.com", arrow, "</a>\n</div></header>\n",
    body,
    "\n<footer class=\"foot\"><div class=\"in\">\n<p class=\"foot-line\">Linnet Labs is part of <a href=\"", linnet, "\">Linnet</a>, fair psychometrics for better teams.</p>\n<ul>", paste0("<li><a href=\"", root, names(tools_of_site), "/\">", vapply(tools_of_site, `[[`, "", "name"), "</a></li>", collapse = ""), "<li><a href=\"https://github.com/linnetlabs\">GitHub</a></li><li><a href=\"", linnet, "\">withlinnet.com</a></li></ul>\n<small>The four tools are free under the MIT license.</small>\n</div></footer>\n</body>\n</html>\n")
}

# ---- finishing the body of a page ----
# Figures become links to the full picture, wide tables scroll, links to a
# repository that is still private lose their link, and headings get an id.
finish <- function(html, path, wide_figures = FALSE) {
  b <- parse_body(html)
  for (n in xml_find_all(b, ".//table[not(ancestor::*[contains(@class, 'table')])]")) { cls <- xml_add_parent(n, "div"); xml_set_attr(xml_parent(n), "class", "table"); xml_set_attr(xml_parent(n), "tabindex", "0") }
  for (n in xml_find_all(b, ".//th[@style] | .//td[@style] | .//col[@style] | .//table[@style]")) xml_set_attr(n, "style", NULL)
  xml_remove(xml_find_all(b, ".//colgroup"))
  for (n in xml_find_all(b, ".//pre")) xml_set_attr(n, "tabindex", "0")
  # Help pages keep inline code on one line, which is too wide for a phone, and add invisible characters.
  for (n in xml_find_all(b, ".//*[contains(@style, 'white-space')]")) xml_set_attr(n, "style", NULL)
  if (!repo_public) for (a in xml_find_all(b, ".//a[contains(@href, 'github.com/BenWiseman') or contains(@href, 'benwiseman.github.io')]")) unwrap(a)
  seen <- xml_attr(xml_find_all(b, ".//*[@id]"), "id")
  for (h in xml_find_all(b, ".//h2[not(@id)] | .//h3[not(@id)]")) {
    id <- gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", tolower(xml_text(h))))
    while (id %in% seen) id <- paste0(id, "-2")
    seen <- c(seen, id); xml_set_attr(h, "id", id)
  }
  gsub("\u2060", "", inner(b), fixed = TRUE)
}
unwrap <- function(node) { for (k in rev(as.list(xml_contents(node)))) xml_add_sibling(node, k, .where = "after"); xml_remove(node) }
figure <- function(src, alt, file, class = "figure", lazy = TRUE) {
  s <- picture_size(file)
  paste0("<figure class=\"", class, "\"><a href=\"", src, "\"><img src=\"", src, "\" width=\"", s[1L], "\" height=\"", s[2L], "\" alt=\"", attr_esc(alt), "\"", if (lazy) " loading=\"lazy\"", "></a></figure>")
}
plain <- function(html, n = 155L) {
  t <- trimws(gsub("\\s+", " ", xml_text(parse_body(html))))
  if (nchar(t) <= n) return(t)
  s <- unlist(strsplit(t, "(?<=[.?!])\\s", perl = TRUE)); k <- cumsum(nchar(s) + 1L) - 1L
  if (k[1L] <= n && k[1L] > 60L) return(paste(s[k <= n], collapse = " "))
  paste0(sub("[,;:]?\\s+\\S*$", "", substr(t, 1L, n)), "\u2026")
}
first_text <- function(html) { p <- xml_find_first(parse_body(html), ".//p[string-length(normalize-space(.)) > 40]"); if (is.na(p)) "" else xml_text(p) }

# ---- R code: highlighting, links, and running it ----
rd_files <- list.files(file.path(io, "man"), "[.]Rd$", full.names = TRUE)
rd_name <- sub("[.]Rd$", "", basename(rd_files))
rd_files <- setNames(rd_files, rd_name)[!rd_name %in% skip_topics]
rd_text <- vapply(rd_files, text_of, "")
for (k in names(text_changes)) for (h in text_changes[[k]]) rd_text[[k]] <- cut_between(rd_text[[k]], h[1L], h[2L], h[3L])
aliases <- lapply(rd_text, function(t) unique(sub("^\\\\alias\\{(.*)\\}$", "\\1", regmatches(t, gregexpr("(?m)^\\\\alias\\{.*\\}$", t, perl = TRUE))[[1L]])))
topic_of <- setNames(rep(names(aliases), lengths(aliases)), gsub("\\\\%", "%", unlist(aliases)))
yml <- yaml::read_yaml(file.path(io, "_pkgdown.yml"))
guides <- Filter(function(g) !identical(g$href, "articles/explorer.html"), yml$navbar$components$articles$menu)
guide_ids <- sub("^articles/(.*)[.]html$", "\\1", vapply(guides, `[[`, "", "href"))
options(downlit.package = "linnetIO", downlit.topic_index = topic_of, downlit.topic_path = "@@REF@@",
  downlit.article_index = setNames(paste0(c(guide_ids, "explorer"), ".html"), c(guide_ids, "explorer")), downlit.article_path = "@@GUIDE@@", downlit.attached = c("ggplot2"))
color_r <- function(html, path, rdname = "") {
  options(downlit.rdname = rdname)
  a <- tempfile(fileext = ".html"); b <- tempfile(fileext = ".html")
  writeLines(enc2utf8(paste0("<!doctype html><html><head><meta charset=\"utf-8\"></head><body>", html, "</body></html>")), a, useBytes = TRUE)
  downlit::downlit_html_path(a, b, classes = downlit::classes_pandoc())
  t <- inner(xml_find_first(read_html(b, encoding = "UTF-8"), "//body"))
  t <- gsub("@@GUIDE@@explorer.html", link_to("explorer/guide.html", path), t, fixed = TRUE)
  t <- gsub("@@GUIDE@@", paste0(up(path), "linnetio/guides/"), t, fixed = TRUE)
  gsub("@@REF@@", paste0(up(path), "linnetio/reference/"), t, fixed = TRUE)
}
installed <- as.character(file.mtime(system.file("Meta", "package.rds", package = "linnetIO")))
run_r <- function(rmd, slug, to, height = 4.4) {
  key <- tempfile(); writeLines(c(rmd, installed, height, "2"), key)
  dir <- file.path(cache, paste0(slug, "-", substr(tools::md5sum(key), 1L, 10L)))
  if (!file.exists(file.path(dir, "page.md"))) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(enc2utf8(rmd), file.path(dir, "page.Rmd"), useBytes = TRUE)
    old <- setwd(dir); on.exit(setwd(old), add = TRUE)
    knitr::opts_chunk$restore(); knitr::opts_knit$restore(); knitr::knit_hooks$restore(); knitr::render_markdown()
    knitr::opts_chunk$set(collapse = TRUE, comment = "#>", dev = "ragg_png", dpi = 190, fig.width = 7, fig.height = height, fig.path = paste0(slug, "-"), error = FALSE, message = FALSE, warning = TRUE)
    # Every page starts afresh, so that it lists only its own references.
    linnet_citations_reset(); keep <- options(width = 75); set.seed(1)
    knitr::knit("page.Rmd", "page.part", quiet = TRUE, envir = new.env(parent = globalenv()))
    grDevices::graphics.off(); options(keep)
    file.rename("page.part", "page.md")
    setwd(old)
  }
  figs <- list.files(dir, "[.]png$", full.names = TRUE)
  if (length(figs)) { dir.create(to, recursive = TRUE, showWarnings = FALSE); file.copy(figs, to, overwrite = TRUE) }
  text_of(file.path(dir, "page.md"))
}
# Pictures that stand alone become figures.
figures <- function(html, path, files, class = "figure plot") {
  b <- parse_body(html)
  for (p in xml_find_all(b, ".//p[img and count(*) = 1 and normalize-space(.) = ''] | .//div[@class = 'figure' and img]")) {
    i <- xml_find_first(p, "./img"); src <- xml_attr(i, "src")
    xml_replace(p, fragment(figure(src, xml_attr(i, "alt"), file.path(files, src), class))[[1L]])
  }
  inner(b)
}

# ---- start with an empty output for the generated parts ----
unlink(file.path(out, c("linnetio", "concord", "squawkbox")), recursive = TRUE)
for (d in c("linnetio/guides", "linnetio/reference", "concord", "squawkbox", "explorer")) dir.create(file.path(out, d), recursive = TRUE, showWarnings = FALSE)
repo <- function(name) paste0("https://github.com/linnetlabs/", name)
menu$explorer <- list(c("explorer/index.html", "Overview"), c("explorer/guide.html", "Full guide"))
menu$linnetio <- c(list(c("linnetio/index.html", "Overview")), Map(function(id, g) c(paste0("linnetio/guides/", id, ".html"), g$text), guide_ids, guides), list(c("linnetio/reference/index.html", "All functions"), c("linnetio/news.html", "News")))
menu$concord <- list(c("concord/index.html", "Overview"), c("concord/examples.html", "Concord in 30 seconds"), c("concord/skill.html", "Commands for agents"), c("concord/benchmarks.html", "Benchmarks"), c("concord/paper.html", "Paper"), c(repo("concord"), "Source on GitHub"))
menu$squawkbox <- list(c("squawkbox/index.html", "Overview"), c("squawkbox/two-agents.html", "Two agents, one broker"), c("squawkbox/spec.html", "Technical spec"), c("squawkbox/python.html", "Install with pip"), c(repo("squawkbox"), "Source on GitHub"))

# ---- linnetIO: help pages ----
math <- function(x) { for (r in list(c("\\le", "\u2264"), c("\\ge", "\u2265"), c("\\approx", "\u2248"), c("{,}", ","), c("^2", "\u00b2"))) x <- gsub(r[1L], r[2L], x, fixed = TRUE); x }
macros <- tools::loadPkgRdMacros(io)
short_names <- function(topic) {
  t <- tryCatch(rd_text[[topic]], error = function(e) "")
  a <- aliases[[topic]]
  s3 <- regmatches(t, gregexpr("\\\\method\\{[^}]*\\}\\{[^}]*\\}", t))[[1L]]
  if (length(s3)) return(unique(sub("\\\\method\\{([^}]*)\\}\\{([^}]*)\\}", "\\1(<\\2>)", s3)))
  is_fun <- vapply(a, function(n) exists(n, asNamespace("linnetIO")) && is.function(get(n, asNamespace("linnetIO"))), NA)
  a <- a[!grepl("-package$", a) | length(a) == 1L]
  is_fun <- is_fun[a]
  if (any(is_fun)) paste0(a[is_fun], "()") else a
}
title_of <- function(topic) { d <- tools::parse_Rd(textConnection(rd_text[[topic]]), macros = macros, encoding = "UTF-8", fragment = FALSE); t <- d[vapply(d, attr, "", "Rd_tag") == "\\title"][[1L]]; trimws(gsub("\\s+", " ", paste(unlist(t), collapse = ""))) }
titles <- vapply(names(rd_text), title_of, "")
links <- setNames(paste0("@@REF@@", topic_of, ".html"), names(topic_of))
examples_of <- function(topic, rd) {
  f <- tempfile(); suppressWarnings(tools::Rd2ex(rd, f, commentDontrun = TRUE, commentDonttest = FALSE))
  if (!file.exists(f)) return(NULL)
  x <- readLines(f, encoding = "UTF-8")
  i <- grep("^### [*][*] Examples", x); if (!length(i)) return(NULL)
  x <- x[-seq_len(i[1L])]
  x <- x[!grepl("^## (Not run|End\\(Not run\\)|No test|End\\(No test\\)|Don't show|End\\(Don't show\\)).*$|^options\\(opts\\)|^base::", trimws(x))]
  skip <- grepl("^##D ?", x)
  x[skip] <- sub("^##D ?", "", x[skip])
  while (length(x) && !nzchar(trimws(x[1L]))) { x <- x[-1L]; skip <- skip[-1L] }
  while (length(x) && !nzchar(trimws(x[length(x)]))) { skip <- skip[-length(x)]; x <- x[-length(x)] }
  if (!length(x)) return(NULL)
  blank <- !nzchar(trimws(x)); for (k in which(blank)) if (k > 1L) skip[k] <- skip[k - 1L]
  runs <- rle(skip); ends <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1L
  chunks <- vapply(seq_along(ends), function(k) paste0("```{r", if (runs$values[k]) ", eval=FALSE", ", fig.cap=\"Figure drawn by this example\"}\n", paste(x[starts[k]:ends[k]], collapse = "\n"), "\n```"), "")
  # Plots that an example only stores are shown after it.
  show <- "```{r, include=FALSE}\n.plots <- Filter(function(n) any(grepl(\"^gg|_plot$|_stack$|_fan$\", class(get(n)))), ls())\n.plots <- head(.plots[order(vapply(.plots, function(n) match(n, all.names(parse(text = .code))), 1L))], 3L)\n```\n\n```{r, code=.plots, eval=length(.plots) > 0L, echo=length(.plots) > 0L, fig.cap=\"Figure drawn by this example\"}\n```"
  list(before = paste0("```{r, include=FALSE}\n.code <- ", paste(deparse(paste(x, collapse = "\n"), width.cutoff = 500L), collapse = ""), "\nlibrary(linnetIO)\n```"), chunks = paste(chunks, collapse = "\n\n"), after = show)
}
to_list <- function(tab) {
  rows <- xml_find_all(tab, "./tr | ./tbody/tr")
  paste0("<dl class=\"args\">", paste(vapply(rows, function(r) { d <- xml_find_all(r, "./td"); paste0("<dt>", esc(trimws(xml_text(d[[1L]]))), "</dt><dd>", inner(d[[2L]]), "</dd>") }, ""), collapse = ""), "</dl>")
}
topic_page <- function(topic) {
  path <- paste0("linnetio/reference/", topic, ".html")
  src <- tempfile(fileext = ".Rd"); writeLines(enc2utf8(rd_text[[topic]]), src, useBytes = TRUE)
  rd <- tools::parse_Rd(src, macros = macros, encoding = "UTF-8")
  f <- tempfile(fileext = ".html")
  suppressWarnings(tools::Rd2HTML(rd, out = f, package = "linnetIO", stages = c("build", "install", "render"), Links = links, Links2 = character(), dynamic = FALSE))
  d <- read_html(f, encoding = "UTF-8")
  for (n in xml_find_all(d, "//code[@class='reqn']")) { xml_text(n) <- math(xml_text(n)); unwrap(n) }
  for (a in xml_find_all(d, "//a[starts-with(@href, '../../')]")) {
    m <- regmatches(xml_attr(a, "href"), regexec("^../../([^/]+)/(?:html|help)/(.*)[.]html", xml_attr(a, "href")))[[1L]]
    to <- if (length(m)) tryCatch(downlit::href_topic(m[3L], m[2L]), error = function(e) NA) else NA
    if (is.null(to) || is.na(to)) unwrap(a) else xml_set_attr(a, "href", to)
  }
  h2 <- xml_find_first(d, "//h2")
  parts <- list(); now <- NULL
  for (n in as.list(xml_find_all(h2, "./following-sibling::*"))) {
    if (xml_name(n) %in% c("hr", "script") || grepl("Package .*Index", xml_text(n)) && xml_name(n) == "div") next
    if (xml_name(n) == "h3") { now <- xml_text(n); parts[[now]] <- character(); next }
    if (is.null(now)) next
    html <- if (xml_name(n) == "table" && identical(xml_attr(n, "role"), "presentation")) to_list(n) else if (xml_name(n) == "pre") paste0("<pre class=\"sourceCode r\"><code>", esc(trimws(xml_text(n), "right")), "</code></pre>") else as.character(n, options = "as_html")
    parts[[now]] <- c(parts[[now]], html)
  }
  about <- plain(paste0("<p>", esc(sub("[.]$", "", titles[[topic]])), ". ", esc(first_text(paste(parts$Description, collapse = ""))), "</p>"))
  sect <- function(n, label = n) if (length(parts[[n]])) paste0("<h2>", esc(label), "</h2>\n", paste(parts[[n]], collapse = "\n")) else ""
  rest <- setdiff(names(parts), c("Description", "Usage", "Arguments", "Examples", "See Also", "References", "Value", "Author(s)"))
  html <- paste(c(paste(parts$Description, collapse = "\n"), sect("Usage"), sect("Arguments"), sect("Value", "What you get"), vapply(rest, sect, ""), sect("References"), sect("See Also", "See also")), collapse = "\n")
  ex <- examples_of(topic, rd)
  if (length(ex)) {
    md <- run_r(paste(ex$before, ex$chunks, if (topic != "launch_linnet") ex$after, sep = "\n\n"), paste0("ref-", gsub("[^A-Za-z0-9_]", "-", topic)), file.path(out, "linnetio/reference"))
    html <- paste0(html, "\n<h2>Examples</h2>\n", figures(pandoc(md, "markdown-implicit_figures-tex_math_dollars-citations"), path, file.path(out, "linnetio/reference")))
  }
  html <- color_r(html, path, topic)
  names <- short_names(topic)
  add_page(path, titles[[topic]], paste0("<p class=\"fn\">", esc(paste(names, collapse = ", ")), "</p>\n<h1>", esc(titles[[topic]]), "</h1>\n", finish(html, path)), about, "linnetio", FALSE, name = if (length(names)) sub("[(].*$", "", names[1L]))
}
resolve <- function(x) {
  m <- regmatches(x, regexec("^starts_with\\(\"(.*)\"\\)$", x))[[1L]]
  if (length(m)) return(unique(unname(topic_of[startsWith(names(topic_of), m[2L])])))
  if (x %in% skip_topics) return(character())
  t <- if (x %in% names(rd_text)) x else unname(topic_of[x])
  if (is.na(t)) stop("The reference index names a topic without a help page: ", x)
  t
}
groups <- lapply(yml$reference, function(s) { s$topics <- unique(unlist(lapply(s$contents, resolve))); s$desc <- if (!is.null(s$desc) && s$desc %in% names(index_changes)) index_changes[[s$desc]] else s$desc; s })
listed <- unique(unlist(lapply(groups, `[[`, "topics")))
left <- setdiff(names(rd_text), listed)
if (length(left)) stop("Help pages missing from the reference index: ", paste(left, collapse = ", "))
cat("help pages:", length(listed), "\n")
for (t in listed) tryCatch(topic_page(t), error = function(e) stop("Help page ", t, ": ", conditionMessage(e), call. = FALSE))
index <- paste(vapply(groups, function(g) paste0("<section class=\"group\"><h2>", esc(g$title), "</h2>\n", if (!is.null(g$desc)) paste0("<p>", esc(g$desc), "</p>\n"), "<ul class=\"fns\">",
  paste(vapply(g$topics, function(t) { n <- short_names(t); paste0("<li data-text=\"", attr_esc(tolower(paste(c(n, aliases[[t]], titles[[t]], g$title), collapse = " "))), "\"><a href=\"", t, ".html\"><code>", paste(esc(utils::head(n, 4L)), collapse = "</code> <code>"), "</code></a><span>", esc(titles[[t]]), "</span></li>") }, ""), collapse = "\n"), "</ul></section>"), ""), collapse = "\n")
add_page("linnetio/reference/index.html", "All functions of linnetIO", finish(paste0("<h1>All functions</h1>\n<p class=\"lead\">Every function has a page with its arguments and what it returns. The examples were run for this site.</p>\n<label for=\"find\">Find a function</label>\n<input class=\"find\" id=\"find\" type=\"search\" autocomplete=\"off\" placeholder=\"For example: t test, reliability, teams\">\n<p class=\"found\" role=\"status\"></p>\n", index), "linnetio/reference/index.html"), "Every function of the R package linnetIO, by task: plan a study, check a scale, compare groups, fit models, report results.", "linnetio")

# ---- linnetIO: guides, overview, news ----
guide_page <- function(id, path, tool, title = NULL) {
  t <- text_of(file.path(io, "vignettes", paste0(id, ".Rmd")))
  yaml_end <- regexpr("\n---\n", t, fixed = TRUE)
  head <- yaml::yaml.load(gsub("!expr", "", substr(t, 5L, yaml_end)))
  dir <- dirname(file.path(out, path))
  md <- run_r(substr(t, yaml_end + 5L, nchar(t)), paste0("guide-", id), dir)
  html <- color_r(figures(pandoc(md, "markdown-implicit_figures-tex_math_dollars-citations"), path, dir), path)
  # The guides link to each other by file name.
  for (g in guide_ids) html <- gsub(paste0("href=\"", g, ".html"), paste0("href=\"", up(path), "linnetio/guides/", g, ".html"), html, fixed = TRUE)
  html <- gsub("href=\"explorer.html", paste0("href=\"", link_to("explorer/guide.html", path)), html, fixed = TRUE)
  add_page(path, head$title, paste0("<h1>", esc(head$title), "</h1>\n", finish(html, path)), plain(paste0("<p>", esc(first_text(html)), "</p>")), tool)
}
cat("guides\n")
for (id in guide_ids) guide_page(id, paste0("linnetio/guides/", id, ".html"), "linnetio")
guide_page("explorer", "explorer/guide.html", "explorer")
not_yet <- "linnetIO is not yet on CRAN, the public library of R packages. This line works as soon as it is."
t <- text_of(file.path(io, "README.md"))
t <- cut_between(t, "## Install\n", "\n## A small, reproducible example", paste0("## Install\n\n", if (!on_cran) paste0(not_yet, "\n\n"), "```r\ninstall.packages(\"linnetIO\")\n```\n\nOptional analyses may ask you to install an additional package such as `psych`,\n`lavaan`, or `lme4`. Their help pages identify those requirements.\n\n## A small, reproducible example"))
t <- cut_between(t, "## Explore in Shiny\n", "\n## Function guide", paste0("## An app for the same methods\n\n[Linnet Explorer](../explorer/) runs these functions for you. It asks what you\nwant to find out, reads your file, and writes the report. You need no code.\n\n", text_of("src/plots.Rmd"), "\n## Function guide"))
t <- swap(t, "```r\nlibrary(linnetIO)\n", "```{r}\nlibrary(linnetIO)\n")
md <- run_r(t, "readme", file.path(out, "linnetio"))
html <- color_r(figures(pandoc(sub("^# [^\n]*\n", "", md), "markdown-implicit_figures-tex_math_dollars-citations+gfm_auto_identifiers"), "linnetio/index.html", file.path(out, "linnetio")), "linnetio/index.html")
html <- sub("<p>", "<p class=\"lead\">", html, fixed = TRUE)
add_page("linnetio/index.html", "linnetIO", paste0("<h1>linnetIO</h1>\n", finish(html, "linnetio/index.html")), "An R package for industrial-organizational psychology: plan studies, check scales, compare groups, fit models, and report results in APA style.", "linnetio")
html <- color_r(pandoc(text_of(file.path(io, "NEWS.md"))), "linnetio/news.html")
html <- gsub("(</?)h1", "\\1h2", html)
add_page("linnetio/news.html", "News", paste0("<h1>News</h1>\n", finish(html, "linnetio/news.html")), "What changed in each version of the R package linnetIO.", "linnetio")

# ---- Concord and Squawkbox: their own Markdown ----
markdown_page <- function(tool, root, file, path, map, title = NULL, from = "gfm", extra = character(), about = NULL, media = character()) {
  t <- text_of(file.path(root, file))
  if (startsWith(t, "---\n")) { e <- regexpr("\n---\n", t, fixed = TRUE); meta <- yaml::yaml.load(substr(t, 5L, e)); if (from == "gfm") t <- substr(t, e + 5L, nchar(t)) else if (is.null(title)) title <- meta$title }
  html <- pandoc(t, from, extra, file.path(root, dirname(file)))
  b <- parse_body(html)
  for (p in xml_find_all(b, ".//p[.//img[contains(@src, 'img.shields.io')]]")) xml_remove(p)
  h1 <- xml_find_first(b, ".//h1")
  if (from == "gfm" && !is.na(h1)) { if (is.null(title)) title <- xml_text(h1); shown <- inner(h1); xml_remove(h1) } else shown <- esc(title)
  if (from != "gfm") for (h in xml_find_all(b, ".//h1")) xml_name(h) <- "h2"
  here <- dirname(file)
  for (a in xml_find_all(b, ".//a[@href]")) {
    h <- xml_attr(a, "href")
    if (h %in% c("https://linnetlabs.org", "https://linnetlabs.org/")) { xml_set_attr(a, "href", link_to("index.html", path)); next }
    if (grepl("^[a-z]+:|^#", h)) next
    hash <- if (grepl("#", h)) sub("^[^#]*", "", h) else ""
    f <- gsub("(^|/)[.]/", "\\1", sub("^[.]/", "", paste0(if (here != ".") paste0(here, "/"), sub("#.*$", "", h))))
    while (grepl("[^/]+/[.][.]/", f)) f <- sub("[^/]+/[.][.]/", "", f)
    key <- sub("/$", "", f)
    if (key %in% names(map)) xml_set_attr(a, "href", paste0(link_to(map[[key]], path), hash))
    else { if (!file.exists(file.path(root, f))) stop(tool, ": ", file, " links to a missing file: ", h); xml_set_attr(a, "href", paste0(repo(tool), if (dir.exists(file.path(root, f))) "/tree/main/" else "/blob/main/", f, hash)) }
  }
  for (i in xml_find_all(b, ".//img")) {
    s <- xml_attr(i, "src"); m <- media[[basename(s)]]
    if (is.null(m)) stop(tool, ": no picture for ", s)
    alt <- xml_attr(i, "alt"); if (is.na(alt)) alt <- xml_text(xml_find_first(i, "./ancestor::figure/figcaption"))
    new <- if (grepl("[.]mp4$", m)) { z <- picture_size(sub("mp4$", "webp", m)); paste0("<figure class=\"figure\"><video controls muted loop playsinline preload=\"none\" poster=\"", sub("mp4$", "webp", m), "\" width=\"", z[1L], "\" height=\"", z[2L], "\" aria-label=\"", attr_esc(alt), "\"><source src=\"", m, "\" type=\"video/mp4\"></video></figure>") } else figure(m, alt, m)
    host <- xml_find_first(i, "./ancestor::figure"); if (is.na(host)) host <- xml_find_first(i, "./ancestor::p")
    cap <- xml_find_first(host, "./figcaption")
    new <- if (is.na(cap)) new else sub("</figure>", paste0("<figcaption>", inner(cap), "</figcaption></figure>"), new, fixed = TRUE)
    xml_replace(host, fragment(new)[[1L]])
  }
  html <- inner(b)
  add_page(path, title, paste0("<h1>", shown, "</h1>\n", finish(html, path)), if (is.null(about)) plain(paste0("<p>", esc(first_text(html)), "</p>")) else about, tool)
}
cat("Concord and Squawkbox\n")
for (f in list(c("concord", "fig_scaling.webp"), c("squawkbox", "squawkbox-ui.webp"), c("squawkbox", "demo.mp4"), c("squawkbox", "demo.webp"))) file.copy(file.path("src/media", f[2L]), file.path(out, f[1L], f[2L]), overwrite = TRUE)
map <- c("." = "concord/index.html", "README.md" = "concord/index.html", "examples" = "concord/examples.html", "examples/README.md" = "concord/examples.html", "eval" = "concord/benchmarks.html", "eval/README.md" = "concord/benchmarks.html", "paper" = "concord/paper.html", "paper/paper.md" = "concord/paper.html", "skills/concord/SKILL.md" = "concord/skill.html")
markdown_page("concord", concord, "README.md", "concord/index.html", map, about = "Concord finds where a repository contradicts itself, in code and in docs, names the file and the line, and keeps internal codenames out of public files.")
markdown_page("concord", concord, "examples/README.md", "concord/examples.html", map)
markdown_page("concord", concord, "skills/concord/SKILL.md", "concord/skill.html", map, about = "The commands of Concord for AI agents: lint, find, read, radar, graph, coverage, topics.")
markdown_page("concord", concord, "eval/README.md", "concord/benchmarks.html", map)
markdown_page("concord", concord, "paper/paper.md", "concord/paper.html", map, from = "markdown", extra = c("--citeproc", "--bibliography=paper.bib"), media = list("fig_scaling.png" = "fig_scaling.webp"))
map <- c("." = "squawkbox/index.html", "README.md" = "squawkbox/index.html", "SPEC.md" = "squawkbox/spec.html", "examples/two-agents.md" = "squawkbox/two-agents.html", "python/README.md" = "squawkbox/python.html")
markdown_page("squawkbox", squawkbox, "README.md", "squawkbox/index.html", map, title = "Squawkbox", media = list("demo.gif" = "demo.mp4", "squawkbox-ui.png" = "squawkbox-ui.webp"), about = "Squawkbox is a local message channel for AI coding agents that work in the same repository. Any agent that speaks MCP can join.")
markdown_page("squawkbox", squawkbox, "examples/two-agents.md", "squawkbox/two-agents.html", map)
markdown_page("squawkbox", squawkbox, "SPEC.md", "squawkbox/spec.html", map)
markdown_page("squawkbox", squawkbox, "python/README.md", "squawkbox/python.html", map)

# ---- home and Explorer ----
answers <- jsonlite::fromJSON("data/answers.json", simplifyVector = FALSE)
rows_of <- function(a) if (length(a$rows)) paste0("<dl class=\"rows\">", paste(vapply(a$rows, function(r) paste0("<div><dt>", esc(r$label), "</dt><dd>", esc(r$text), "</dd></div>"), ""), collapse = ""), "</dl>") else ""
said <- function(a) paste0("<p class=\"answer\">", esc(unlist(a$answer)), "</p>", collapse = "")
asked <- function(a) paste0("<p class=\"asked\">", esc(a$ask), if (length(a$who)) paste0(" ", toupper(substr(a$who, 1L, 1L)), substring(a$who, 2L), "."), "</p>")
fill <- function(t, name, with) swap(t, paste0("{{", name, "}}"), with)
one <- answers[[which(vapply(answers, function(a) identical(a$id, "differ"), NA))]]
h <- text_of("src/home.html")
h <- fill(h, "card", paste0("<div class=\"card\">", asked(one), said(one), rows_of(one), "</div>"))
h <- fill(h, "get", if (on_cran) "Installs with<br><code>install.packages(\"linnetIO\")</code>" else "Not on CRAN yet. Once it is, it installs with<br><code>install.packages(\"linnetIO\")</code>")
code <- color_r("<pre class=\"sourceCode r\"><code>library(linnetIO)\n\nfit &lt;- congruence(survey, x = workload, y = support,\n                  outcome = strain)\nautoplot(fit, which = \"surface\")</code></pre>", "index.html")
h <- fill(h, "surface", paste0(code, figure("assets/answers/surface.png", "A response surface of strain over workload and support. Strain is lowest where support is far above workload and highest where workload is far above support.", "docs/assets/answers/surface.png", "figure plot", FALSE), "<figcaption>Predicted strain is highest where workload is far above support. The data are made up.</figcaption>"))
add_page("index.html", "Linnet Labs", h, "Four free, open-source tools that run on your own computer: Linnet Explorer and linnetIO for people who study work, Concord and Squawkbox for people who build with AI agents.")
fn_link <- function(f, path) { t <- unname(topic_of[f]); if (is.na(t)) stop("No help page for ", f); paste0("<a href=\"", up(path), "linnetio/reference/", t, ".html\"><code>", f, "()</code></a>") }
x <- text_of("src/explorer.html"); path <- "explorer/index.html"
x <- fill(x, "answers", paste0("<div class=\"ask wide\">", paste(vapply(seq_along(answers), function(k) { a <- answers[[k]]
  paste0("<details name=\"ask\"", if (k == 1L) " open", "><summary>", esc(a$goal), "</summary><div class=\"a\">", asked(a), said(a), if (length(a$figure)) figure(paste0("../", a$figure$file), a$alt, file.path("docs", a$figure$file)), rows_of(a), if (length(a$run)) paste0("<p class=\"in-r\">In R: ", paste(vapply(unlist(a$run), fn_link, "", path = path), collapse = ", "), "</p>"), "</div></details>") }, ""), collapse = "\n"), "</div>"))
x <- fill(x, "install", paste0(if (!on_cran) paste0("<p class=\"note\">", not_yet, "</p>"), "<pre class=\"type\"><code>install.packages(\"linnetIO\", dependencies = TRUE)</code></pre>"))
for (s in regmatches(x, gregexpr("\\{\\{shot [^}]*\\}\\}", x))[[1L]]) { p <- strsplit(sub("^\\{\\{shot (.*)\\}\\}$", "\\1", s), "|", fixed = TRUE)[[1L]]; x <- swap(x, s, figure(paste0("pictures/", p[1L], ".webp"), p[2L], paste0(p[1L], ".webp"), "shot wide")) }
add_page(path, "Linnet Explorer", paste0("<h1>Linnet Explorer</h1>\n", finish(x, path)), "A free app for studies of people at work. Say what you want to find out, open your file, and get the method, the answer in plain words, and a report.", "explorer")
add_page("404.html", "Page not found", "<div class=\"in\"><div class=\"hero\"><h1>This page does not exist</h1><p>The address may be old or misspelled. Start again from <a href=\"/\">the home page</a>, or go to <a href=\"/explorer/\">Linnet Explorer</a>, <a href=\"/linnetio/\">linnetIO</a>, <a href=\"/concord/\">Concord</a>, or <a href=\"/squawkbox/\">Squawkbox</a>.</p></div></div>", "This page does not exist.")

# ---- write, then check every link ----
for (p in pages) { f <- file.path(out, p$path); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); writeLines(enc2utf8(frame(p)), f, useBytes = TRUE) }
urls <- setdiff(names(pages), "404.html")
writeLines(c("<?xml version=\"1.0\" encoding=\"UTF-8\"?>", "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">", paste0("<url><loc>", base, sub("(^|/)index[.]html$", "\\1", urls), "</loc></url>"), "</urlset>"), file.path(out, "sitemap.xml"))
ids <- lapply(pages, function(p) { d <- read_html(file.path(out, p$path), encoding = "UTF-8"); i <- xml_attr(xml_find_all(d, "//*[@id]"), "id"); if (anyDuplicated(i)) stop("Two elements share an id on ", p$path, ": ", i[duplicated(i)][1L]); i })
bad <- character(); count <- 0L
for (p in pages) {
  d <- read_html(file.path(out, p$path), encoding = "UTF-8")
  for (u in unique(c(xml_attr(xml_find_all(d, "//*[@href]"), "href"), xml_attr(xml_find_all(d, "//*[@src]"), "src"), xml_attr(xml_find_all(d, "//*[@poster]"), "poster")))) {
    if (grepl("^[a-z]+:", u)) next
    count <- count + 1L
    f <- sub("[#?].*$", "", u); hash <- if (grepl("#", u)) sub("^[^#]*#", "", u) else ""
    full <- if (!nzchar(f)) p$path else if (startsWith(f, "/")) substring(f, 2L) else { q <- paste0(if (dirname(p$path) != ".") paste0(dirname(p$path), "/"), f); while (grepl("[^/.]+/[.][.]/", q)) q <- sub("[^/]+/[.][.]/", "", q); sub("^[.]/", "", q) }
    if (!nzchar(full) || endsWith(full, "/")) full <- paste0(full, "index.html")
    if (!file.exists(file.path(out, full))) bad <- c(bad, paste(p$path, "->", u))
    else if (nzchar(hash) && !is.null(ids[[full]]) && !utils::URLdecode(hash) %in% ids[[full]]) bad <- c(bad, paste(p$path, "->", u, "(no such heading)"))
  }
}
if (length(bad)) { cat(utils::head(bad, 40L), sep = "\n"); stop(length(bad), " broken links") }
cat(length(pages), "pages,", count, "links inside the site, none broken\n")
