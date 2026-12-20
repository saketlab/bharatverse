# clean pkgdown output in docs/; called by .github/workflows/pkgdown.yaml and deploy.sh

site_url <- "https://bharatverse.saketlab.org"
docs_dir <- "docs"
internal_stems <- c("CLAUDE")

# pkgdown renders every top-level .md file
for (stem in internal_stems) {
  for (ext in c(".html", ".md")) {
    p <- file.path(docs_dir, paste0(stem, ext))
    if (file.exists(p)) unlink(p)
  }
}

sitemap_path <- file.path(docs_dir, "sitemap.xml")
if (file.exists(sitemap_path)) {
  sm <- readLines(sitemap_path, warn = FALSE)
  drop_pat <- paste0("/(", paste(c(internal_stems, "404"), collapse = "|"), ")\\.html</loc>")
  sm <- sm[!grepl(drop_pat, sm)]
  writeLines(sm, sitemap_path)
}

llms_path <- file.path(docs_dir, "llms.txt")
if (file.exists(llms_path)) {
  ll <- readLines(llms_path, warn = FALSE)
  drop_pat <- paste0("(", paste(internal_stems, collapse = "|"), ")\\.md")
  ll <- ll[!grepl(drop_pat, ll)]
  writeLines(ll, llms_path)
}

search_path <- file.path(docs_dir, "search.json")
if (file.exists(search_path) && requireNamespace("jsonlite", quietly = TRUE)) {
  sj <- jsonlite::fromJSON(search_path, simplifyVector = FALSE)
  drop_pat <- paste0("(^|/)(", paste(internal_stems, collapse = "|"), ")\\.html$")
  sj <- Filter(function(item) {
    p <- if (length(item$path) == 1L) as.character(item$path) else ""
    !grepl(drop_pat, p, perl = TRUE)
  }, sj)
  jsonlite::write_json(sj, search_path, auto_unbox = TRUE)
}

html_files <- list.files(docs_dir, pattern = "\\.html$", recursive = TRUE, full.names = TRUE)
for (f in html_files) {
  rel <- sub(paste0("^", docs_dir, "/"), "", f)
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")

  # pkgdown 2.2.1 writes curly quotes in the favicon type
  txt <- gsub('type="\u201dimage/svg\\+xml\u201d"', 'type="image/svg+xml"', txt, fixed = FALSE)
  txt <- gsub("type=\u201dimage/svg\\+xml\u201d", 'type="image/svg+xml"', txt, fixed = FALSE)

  if (identical(rel, "404.html")) {
    txt <- gsub('<meta name="robots" content="index, follow">', '<meta name="robots" content="noindex, nofollow">', txt, fixed = TRUE)
    txt <- gsub('<meta name="googlebot" content="[^"]*">', "", txt)
  } else {
    page_url <- if (identical(rel, "index.html")) {
      paste0(site_url, "/")
    } else if (grepl("/index\\.html$", rel)) {
      paste0(site_url, "/", sub("index\\.html$", "", rel))
    } else {
      paste0(site_url, "/", rel)
    }

    # keeps reruns idempotent
    txt <- gsub('<link rel="canonical" href="[^"]*">\\n?', "", txt)
    txt <- gsub('<meta property="og:url" content="[^"]*">\\n?', "", txt)

    # pkgdown omits these on authors, LICENSE and reference/index
    fallback_desc <- paste0(
      "bharatverse: find, compare and combine Indian household surveys ",
      "(NFHS, LASI, NSS) with population, weather and air quality."
    )
    desc_inject <- ""
    if (!grepl('name="description"', txt, fixed = TRUE)) {
      desc_inject <- paste0(desc_inject, '<meta name="description" content="', fallback_desc, '">\n')
    }
    if (!grepl('property="og:description"', txt, fixed = TRUE)) {
      desc_inject <- paste0(desc_inject, '<meta property="og:description" content="', fallback_desc, '">\n')
    }

    inject <- paste0(
      desc_inject,
      '<link rel="canonical" href="', page_url, '">\n',
      '<meta property="og:url" content="', page_url, '">\n',
      "</head>"
    )
    txt <- sub("</head>", inject, txt, fixed = TRUE)
  }

  writeLines(txt, f)
}

message(sprintf("Post-processed %d HTML files in %s/", length(html_files), docs_dir))
