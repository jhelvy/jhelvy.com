library(htmltools)
library(stringr)
library(dplyr)
library(readr)
library(fontawesome)

knitr::opts_chunk$set(
  collapse = TRUE,
  warning = FALSE,
  message = FALSE,
  fig.retina = 3,
  comment = "#>"
)

gscholar_stats <- function(url) {
  cites <- get_cites(url)
  return(glue::glue(
    'Citations: {cites$citations} | h-index: {cites$hindex} | i10-index: {cites$i10index}'
  ))
}

get_cites <- function(url) {
  html <- xml2::read_html(url)
  node <- rvest::html_nodes(html, xpath='//*[@id="gsc_rsb_st"]')
  cites_df <- rvest::html_table(node)[[1]]
  cites <- data.frame(t(as.data.frame(cites_df)[,2]))
  names(cites) <- c('citations', 'hindex', 'i10index')
  return(cites)
}

get_pubs <- function() {
    pubs <- gsheet::gsheet2tbl(
        url = 'https://docs.google.com/spreadsheets/d/1xyzgW5h1rVkmtO1rduLsoNRF9vszwfFZPd72zrNmhmU')
    pubs <- make_citations(pubs)
    pubs$bibtex <- add_bib_doi(pubs$bibtex, pubs$doi)
    pubs$summary <- ifelse(is.na(pubs$summary), FALSE, pubs$summary)
    pubs$stub <- make_stubs(pubs)
    pubs$url_summary <- file.path('research', pubs$stub, "index.html")
    pubs$url_scholar <- ifelse(
      is.na(pubs$id_scholar), NA, 
      glue::glue('https://scholar.google.com/citations?view_op=view_citation&hl=en&user=DY2D56IAAAAJ&citation_for_view=DY2D56IAAAAJ:{pubs$id_scholar}')
    )
    return(pubs)
}

# Adds the sheet's doi as a field in each BibTeX entry that has none, as
# the last field before the entry's closing brace
add_bib_doi <- function(bibtex, doi) {
  missing <- !is.na(bibtex) & !is.na(doi) &
    !str_detect(bibtex, regex("\\bdoi\\s*=", ignore_case = TRUE))
  bibtex[missing] <- paste0(
    str_remove(bibtex[missing], ",?\\s*\\}\\s*$"),
    ",\n  doi={", doi[missing], "}\n}"
  )
  return(bibtex)
}

make_citations <- function(pubs) {
  pubs$citation <- unlist(lapply(split(pubs, 1:nrow(pubs)), make_citation))
  return(pubs)
}

make_citation <- function(pub) {
  if (!is.na(pub$journal)) {
    pub$journal <- glue::glue('_{pub$journal}_.')
  }
  if (!is.na(pub$number)) {
    pub$number <- glue::glue('{pub$number}.')
  }
  if (!is.na(pub$doi)) {
    pub$doi <- make_doi(pub$doi)
  }
  pub$year <- glue::glue("({pub$year})")
  pub$title <- glue::glue('"{pub$title}"')
  pub[,which(is.na(pub))] <- ''
  return(paste(
    pub$author, pub$year, pub$title, pub$journal, 
    pub$number, pub$doi
  ))
}

# Plain-text version of make_citation() for the "Cite" button on each pub:
# the same parts with the markdown stripped (bold self-name, the \\* and †
# advisee markers, the italic journal) and the DOI as a full link
make_plain_citation <- function(pub) {
  parts <- c(
    str_remove_all(pub$author, "\\\\|\\*|†"),
    glue::glue("({pub$year})"),
    glue::glue('"{pub$title}"'),
    if (!is.na(pub$journal)) glue::glue("{pub$journal}."),
    if (!is.na(pub$number)) glue::glue("{pub$number}."),
    if (!is.na(pub$doi)) glue::glue("https://doi.org/{pub$doi}")
  )
  text <- str_replace_all(paste(parts, collapse = " "), "_([^_]+)_", "\\1")
  return(str_remove_all(text, "`"))
}

# Citation styles for the "Cite" pop-up (js/cite.js), as json: APA, MLA,
# and Chicago, plus the BibTeX itself. The styles are built from the pub's
# BibTeX entry in the Google sheet, falling back to the sheet's doi. Pubs
# with no BibTeX get only the plain citation from make_plain_citation().
make_cite_styles <- function(pub) {
  if (is.na(pub$bibtex)) {
    styles <- list(Citation = htmlEscape(make_plain_citation(pub)))
  } else {
    bib <- parse_bibtex(pub$bibtex)
    if (is.null(bib$doi) && !is.na(pub$doi)) { bib$doi <- pub$doi }
    styles <- list(
      APA = cite_apa(bib),
      MLA = cite_mla(bib),
      Chicago = cite_chicago(bib),
      BibTeX = pub$bibtex
    )
  }
  return(as.character(jsonlite::toJSON(styles, auto_unbox = TRUE)))
}

# Reads the fields of one BibTeX entry into a named list (lower-case names,
# plus the entry type). Values may be {braced}, "quoted", or bare, and are
# read in order so an "=" inside a value (e.g. in a url) isn't a new field.
parse_bibtex <- function(bibtex) {
  chars <- strsplit(bibtex, "")[[1]]
  n <- length(chars)
  bib <- list(type = str_to_lower(str_match(bibtex, "@(\\w+)")[, 2]))
  pos <- 1
  repeat {
    rest <- substr(bibtex, pos, n)
    m <- regexpr("(\\w+)\\s*=\\s*", rest, perl = TRUE)
    if (m == -1) { break }
    name <- str_to_lower(str_remove(regmatches(rest, m), "\\s*=\\s*$"))
    i <- pos + m + attr(m, "match.length") - 1
    if (chars[i] == "{") {
      depth <- 0
      j <- i
      repeat {
        if (chars[j] == "{") { depth <- depth + 1 }
        if (chars[j] == "}") { depth <- depth - 1 }
        if (depth == 0 || j == n) { break }
        j <- j + 1
      }
      value <- substr(bibtex, i + 1, j - 1)
    } else if (chars[i] == '"') {
      j <- i + 1
      while (j < n && chars[j] != '"') { j <- j + 1 }
      value <- substr(bibtex, i + 1, j - 1)
    } else {
      j <- i
      while (j < n && !chars[j + 1] %in% c(",", "}", " ", "\n")) { j <- j + 1 }
      value <- substr(bibtex, i, j)
    }
    value <- str_remove_all(value, "[{}]")
    value <- str_replace_all(value, c("\\\\&" = "&", "--" = "\u2013"))
    bib[[name]] <- str_squish(value)
    pos <- j + 1
  }
  bib$authors <- parse_bib_authors(bib$author)
  return(bib)
}

# "Kaplan, Leah and Zoe Szajnfarber" -> list of c(last, given) pairs
parse_bib_authors <- function(author) {
  if (is.null(author)) { return(list()) }
  lapply(str_split(author, "\\s+and\\s+")[[1]], function(a) {
    if (str_detect(a, ",")) {
      parts <- str_trim(str_split_fixed(a, ",", 2))
      return(c(last = parts[1], given = parts[2]))
    }
    words <- str_split(a, "\\s+")[[1]]
    return(c(
      last = words[length(words)],
      given = paste(words[-length(words)], collapse = " ")
    ))
  })
}

# "John Paul" -> "J. P."
bib_initials <- function(given) {
  words <- str_split(given, "\\s+")[[1]]
  words <- words[words != ""]
  return(paste0(str_sub(words, 1, 1), ".", collapse = " "))
}

# Joins names as "A, B, & C" (APA) or "A, B, and C" (MLA, Chicago)
join_names <- function(names, and = "and") {
  if (length(names) == 1) { return(names) }
  if (length(names) == 2 && and == "and") {
    return(paste(names[1], and, names[2]))
  }
  return(paste0(
    paste(names[-length(names)], collapse = ", "), ", ", and, " ",
    names[length(names)]
  ))
}

# Adds closing punctuation unless the text already ends with some
end_with <- function(text, mark = ".") {
  if (str_detect(text, "[.?!]$")) { return(text) }
  return(paste0(text, mark))
}

# Base R only has %||% from 4.4.0 on; the GitHub Actions build runs older R
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

bib_doi <- function(bib) {
  if (!is.null(bib$doi)) { return(paste0("https://doi.org/", bib$doi)) }
  return(bib$url)
}

# Each style returns html (titles in <i>), escaped piece by piece
cite_apa <- function(bib) {
  b <- lapply(bib[names(bib) != "authors"], htmlEscape)
  names <- vapply(bib$authors, function(a) {
    paste0(htmlEscape(a[["last"]]), ", ", bib_initials(a[["given"]]))
  }, character(1))
  container <- b$journal %||% b$booktitle
  out <- paste0(join_names(names, "&amp;"), " (", b$year, "). ")
  if (is.null(container)) {
    out <- paste0(out, "<i>", b$title, "</i>")
    if (!is.null(b$note)) { out <- paste0(out, " (", b$note, ")") }
    out <- paste0(out, ".")
  } else {
    out <- paste0(out, end_with(b$title), " <i>", container, "</i>")
    if (!is.null(b$volume)) { out <- paste0(out, ", <i>", b$volume, "</i>") }
    if (!is.null(b$number)) { out <- paste0(out, "(", b$number, ")") }
    if (!is.null(b$pages)) { out <- paste0(out, ", ", b$pages) }
    out <- paste0(out, ".")
  }
  return(paste(c(out, bib_doi(b)), collapse = " "))
}

cite_mla <- function(bib) {
  b <- lapply(bib[names(bib) != "authors"], htmlEscape)
  a <- lapply(bib$authors, function(x) vapply(x, htmlEscape, character(1)))
  first <- paste0(a[[1]][["last"]], ", ", a[[1]][["given"]])
  authors <- if (length(a) == 1) {
    first
  } else if (length(a) == 2) {
    paste0(first, ", and ", a[[2]][["given"]], " ", a[[2]][["last"]])
  } else {
    paste0(first, ", et al")
  }
  container <- b$journal %||% b$booktitle
  out <- paste0(end_with(authors), " ")
  if (is.null(container)) {
    out <- paste0(out, "<i>", end_with(b$title), "</i> ")
    if (!is.null(b$note)) { out <- paste0(out, b$note, ", ") }
    out <- paste0(out, b$year, ".")
  } else {
    parts <- c(
      paste0("<i>", container, "</i>"),
      if (!is.null(b$volume)) paste("vol.", b$volume),
      if (!is.null(b$number)) paste("no.", b$number),
      b$year,
      if (!is.null(b$pages)) paste("pp.", b$pages)
    )
    out <- paste0(
      out, "&quot;", end_with(b$title), "&quot; ",
      paste(parts, collapse = ", "), "."
    )
  }
  return(paste(c(out, bib_doi(b)), collapse = " "))
}

cite_chicago <- function(bib) {
  b <- lapply(bib[names(bib) != "authors"], htmlEscape)
  a <- lapply(bib$authors, function(x) vapply(x, htmlEscape, character(1)))
  names <- c(
    paste0(a[[1]][["last"]], ", ", a[[1]][["given"]]),
    vapply(a[-1], function(x) paste(x[["given"]], x[["last"]]), character(1))
  )
  container <- b$journal %||% b$booktitle
  out <- paste0(end_with(join_names(names, "and")), " ")
  if (is.null(container)) {
    out <- paste0(out, "<i>", end_with(b$title), "</i> ")
    if (!is.null(b$note)) { out <- paste0(out, end_with(b$note), " ") }
    out <- paste0(out, b$year, ".")
  } else {
    out <- paste0(out, "&quot;", end_with(b$title), "&quot; <i>", container, "</i>")
    if (!is.null(b$volume)) { out <- paste0(out, " ", b$volume) }
    if (!is.null(b$number)) { out <- paste0(out, ", no. ", b$number) }
    out <- paste0(out, " (", b$year, ")")
    if (!is.null(b$pages)) { out <- paste0(out, ": ", b$pages) }
    out <- paste0(out, ".")
  }
  return(paste(c(out, bib_doi(b)), collapse = " "))
}

make_doi <- function(doi) {
  return(glue::glue('DOI: [{doi}](https://doi.org/{doi})'))
}

make_stubs <- function(pubs) {
    journal <- str_to_lower(pubs$journal)
    journal <- str_replace_all(journal, ':', '')
    journal <- str_replace_all(journal, '`', '')
    journal <- str_replace_all(journal, "'", '')
    journal <- str_replace_all(journal, "\\.", '')
    journal <- str_replace_all(journal, "&", '')
    journal <- str_replace_all(journal, ',', '')
    journal <- str_replace_all(journal, '  ', '-')
    journal <- str_replace_all(journal, ' ', '-')
    return(paste0(pubs$year, '-', journal))
}

make_pub_list <- function(pubs, category) {
    x <- pubs[which(pubs$category == category),]
    pub_list <- list()
    for (i in 1:nrow(x)) {
      pub_list[[i]] <- make_pub(x[i,], index = i)
    }
    return(htmltools::HTML(paste(unlist(pub_list), collapse = "")))
}

# Research page: horizontal carousel of the pubs marked 1 in the sheet's
# "highlight" column, newest first. Styled by css/research.css; the
# prev / next arrows on either side and the dots below are js/highlights.js.
make_highlights <- function(pubs) {
  x <- arrange(pubs[which(pubs$highlight == 1), ], desc(pub_date))
  cards <- lapply(split(x, seq_len(nrow(x))), make_highlight)
  nav_button <- function(dir, label, icon) {
    tags$button(
      type = "button", class = "highlights-arrow", `data-dir` = dir,
      `aria-label` = label, title = label, make_icon(icon)
    )
  }
  # One dot per card; data-index is the card's position, from 0
  dots <- lapply(seq_len(nrow(x)), function(i) {
    label <- paste("Go to highlight", i)
    tags$button(
      type = "button", class = "highlights-dot", `data-index` = i - 1,
      `aria-label` = label, title = label
    )
  })
  return(tagList(
    div(
      class = "highlights",
      nav_button("prev", "Previous highlight", "fas fa-chevron-left"),
      div(class = "highlights-track", cards),
      nav_button("next", "Next highlight", "fas fa-chevron-right"),
      div(class = "highlights-dots", dots)
    ),
    tags$script(src = "js/highlights.js")
  ))
}

# One card: key figure, journal & year, title, and the one or two sentence
# finding from the sheet's "finding" column (the haiku stands in until a
# pub has one). The figure and title go to the summary page if there is one.
make_highlight <- function(pub) {
  url <- if (pub$summary) pub$url_summary else pub$url_pub
  target <- if (pub$summary) "_self" else "_blank"
  finding <- pub[["finding"]]
  if (is.null(finding) || is.na(finding)) {
    finding <- paste(pub$haiku1, pub$haiku2, pub$haiku3, sep = " &#8226; ")
  }
  image <- NULL
  if (isTRUE(pub$image)) {
    image <- a(
      class = "highlight-image", href = url, target = target,
      img(
        src = file.path("research", pub$stub, paste0(pub$stub, ".png")),
        alt = paste("Key figure from", pub$title)
      )
    )
  }
  links <- c()
  if (pub$summary) {
    links <- c(links, as.character(icon_link(
      icon = "fas fa-external-link-alt",
      text = "Summary",
      url  = pub$url_summary,
      class = "icon-link-summary",
      target = "_self"
    )))
  }
  if (!is.na(pub$url_pub)) {
    links <- c(links, as.character(icon_link(
      icon = "fas fa-external-link-alt",
      text = "View",
      url  = pub$url_pub
    )))
  }
  if (!is.na(pub$url_pdf)) {
    links <- c(links, as.character(icon_link(
      icon = "fa fa-file-pdf",
      text = "PDF",
      url  = pub$url_pdf
    )))
  }
  return(tags$article(
    class = "highlight-card",
    image,
    div(
      class = "highlight-body",
      div(class = "highlight-meta", paste(pub$journal, pub$year, sep = " · ")),
      p(class = "highlight-title", a(href = url, target = target, pub$title)),
      div(
        class = "highlight-finding",
        HTML(markdown::renderMarkdown(text = finding))
      ),
      div(class = "highlight-links", HTML(paste(links, collapse = "")))
    )
  ))
}

make_pub <- function(pub, index = NULL) {
  header <- FALSE
  altmetric <- make_altmetric(pub)
  if (is.null(index)) {
    cite <- pub$citation
    icons <- make_icons(pub)
  } else {
    cite <- glue::glue('{index}) {pub$citation}')
    icons <- glue::glue('<ul style="list-style: none;"><li>{make_icons(pub)}</li></ul>')
    if (index == 1) { header <- TRUE }
  }
  # return(markdown_to_html(cite))
  return(htmltools::HTML(glue::glue(
    '<div class="pub">
    <div class="grid">
    <div class="g-col-11"> {markdown_to_html(cite)} </div>
    <div class="g-col-1"> {altmetric} </div>
    </div>
    {icons}
    </div>{make_haiku(pub, header)}'
  )))
}

# Altmetric donut for any pub with a DOI, or failing that a publication URL
# (Altmetric's data-uri lookup). data-hide-no-mentions hides the badge when
# Altmetric has no mentions, so pubs it doesn't track show nothing.
make_altmetric <- function(pub) {
  altmetric <- ""
  if (!is.na(pub$doi)) {
    id <- glue::glue('data-doi="{pub$doi}"')
  } else if (!is.na(pub$url_pub) && str_detect(pub$url_pub, "arxiv\\.org/abs/")) {
    arxiv_id <- str_remove(str_extract(pub$url_pub, "arxiv\\.org/abs/[^?#]+"), "arxiv\\.org/abs/")
    id <- glue::glue('data-arxiv-id="{arxiv_id}"')
  } else if (!is.na(pub$url_pub)) {
    id <- glue::glue('data-uri="{pub$url_pub}"')
  } else {
    return(altmetric)
  }
  altmetric <- glue::glue('<div data-badge-type="donut" {id} data-hide-no-mentions="true" class="altmetric-embed"></div>')
  return(altmetric)
}

make_haiku <- function(pub, header = FALSE) {
  html <- ""
  haiku <- em(
    pub$haiku1, HTML("&#8226;"), 
    pub$haiku2, HTML("&#8226;"), 
    pub$haiku3
  )
  if (!is.na(pub$haiku1)) {
    if (header) {
      html <- as.character(aside_center(list(
        HTML("<b>Haiku Summary</b>"), br(), haiku))
      )
    } else {
      html <- as.character(aside_center(list(haiku)))
    }
  }
  return(html)
}

aside <- function(text) {
  return(tag("aside", list(text)))
}

center <- function(text) {
  return(tag("center", list(text)))
}

aside_center <- function(text) {
  return(aside(center(list(text))))
}

aside_center_b <- function(text) {
  return(aside(center(list(tag("b", text)))))
}

markdown_to_html <- function(text) {
  if (is.null(text)) { return(text) }
  
  # Replace the author names with underlined last names
  text <- gsub(
    pattern = "\\\\\\*([^,]+), ([^,]+)", 
    replacement = "<u>\\\\*\\1</u>, \\2", 
    text
  )
  text <- gsub(
    pattern = "\\\\\\*\\\\\\*([^,]+), ([^,]+)", 
    replacement = "<u>\\\\*\\\\*\\1</u>, \\2",
    text
  )
  text <- gsub(
    pattern = "†([^,]+), ([^,]+)",
    replacement = "<sup>†</sup><u>\\1</u>, \\2",
    text
  )

  # Render the text as HTML
  return(HTML(markdown::renderMarkdown(text = text)))
}

make_icons <- function(pub) {
  html <- c()
  if (pub$summary) {
    html <- c(html, as.character(icon_link(
      icon = "fas fa-external-link-alt",
      text = "Summary",
      url  = pub$url_summary, 
      class = "icon-link-summary", 
      target = "_self"
    )))      
  }
  if (!is.na(pub$url_pub)) {
    html <- c(html, as.character(icon_link(
      icon = "fas fa-external-link-alt",
      text = "View",
      url  = pub$url_pub
    )))
  }
  if (!is.na(pub$url_pdf)) {
    html <- c(html, as.character(icon_link(
      icon = "fa fa-file-pdf",
      text = "PDF",
      url  = pub$url_pdf
    )))
  }
  if (!is.na(pub$url_repo)) {
    html <- c(html, as.character(icon_link(
      icon = "fab fa-github",
      text = "Code & Data",
      url  = pub$url_repo
    )))
  }
  if (!is.na(pub$url_other)) {
    html <- c(html, as.character(icon_link(
      icon = "fas fa-external-link-alt",
      text = pub$other_label,
      url  = pub$url_other
    )))
  }
  # Optional second "other" link (url_other2 / other2_label columns)
  url_other2 <- pub[["url_other2"]]
  if (!is.null(url_other2) && !is.na(url_other2)) {
    html <- c(html, as.character(icon_link(
      icon = "fas fa-external-link-alt",
      text = pub$other2_label,
      url  = url_other2
    )))
  }
  if (!is.na(pub$url_rg)) {
    html <- c(html, as.character(icon_link(
      icon = "ai ai-researchgate",
      # text = "&nbsp;",
      text = "RG",
      url  = pub$url_rg
    )))
  }
  if (!is.na(pub$url_scholar)) {
    html <- c(html, as.character(icon_link(
      icon = "ai ai-google-scholar",
      # text = "&nbsp;",
      text = "Scholar",
      url  = pub$url_scholar
    )))
  }
  # Opens the pop-up of citation styles from make_cite_styles(); see
  # js/cite.js
  html <- c(html, as.character(tags$button(
    type = "button",
    class = "icon-link cite-button",
    title = "Cite this",
    `data-cite` = make_cite_styles(pub),
    make_icon_text("fas fa-quote-left", "Cite")
  )))
  return(paste(html, collapse = ""))
}

# The icon_link() function is in {distilltools}, but I've modified this
# one to include  a custom class to be able to have more control over the
# CSS and an optional target argument

icon_link <- function(
  icon = NULL,
  text = NULL,
  url = NULL,
  class = "icon-link",
  target = "_blank"
) {
  if (!is.null(icon)) {
    text <- make_icon_text(icon, text)
  }
  return(htmltools::a(
    href = url, text, class = class, target = target, rel = "noopener"
  ))
}

make_icon_text <- function(icon, text) {
  return(HTML(paste0(make_icon(icon), " ", text)))
}

make_icon <- function(icon) {
  return(tag("i", list(class = icon)))
}

last_updated <- function() {
  return(span(
    paste0(
      'Last updated on ',
      format(Sys.Date(), format="%B %d, %Y")
    ),
    style = "font-size:0.8rem;")
  )
}

make_media_list <- function() {
  media <- gsheet::gsheet2tbl(
    url = 'https://docs.google.com/spreadsheets/d/1xyzgW5h1rVkmtO1rduLsoNRF9vszwfFZPd72zrNmhmU/edit#gid=2088158801')
  temp <- media %>%
    mutate(
      year = format(date, format = "%Y"),
      date = format(date, format = "%b %d, %Y"),
      outlet = paste0("**", outlet, "**"),
      post = paste0("- ", date, " - ", outlet, ": ", post)
    )
  # One ### heading per year, newest first, so each year is in the TOC.
  # Explicit ids, since pandoc can't make one from a heading that's a number
  years <- sort(unique(temp$year), decreasing = TRUE)
  sections <- vapply(years, function(y) {
    paste0(
      "### ", y, " {#media-", y, "}\n\n",
      paste(temp$post[temp$year == y], collapse = "\n")
    )
  }, character(1))
  return(paste(sections, collapse = "\n\n"))
}

# Teaching page: build the collapsible "Past semesters" pill list for one
# course from content/courses.csv. Semesters with no url (no archived site)
# render as unlinked pills. Returned as a single line of html -- pandoc ends
# a raw html block at the first blank line.
make_semesters <- function(stub, file = file.path('content', 'courses.csv')) {
  d <- readr::read_csv(file, show_col_types = FALSE) %>%
    filter(course == stub) %>%
    # reverse chronological, Fall ahead of Spring within a year
    arrange(desc(year), desc(term == "Fall"))
  pills <- ifelse(
    is.na(d$url),
    glue::glue('<span>{d$term} {d$year}</span>'),
    glue::glue('<a href="{d$url}">{d$term} {d$year}</a>')
  )
  return(paste0(
    '<details class="semesters"><summary>Semesters Taught (', nrow(d),
    ')</summary><div class="semester-pills">', paste(pills, collapse = ''),
    '</div></details>'
  ))
}

# Lab page: build the People section from content/lab.csv. Current members
# are grouped by position; alumni follow in one group, in csv order. Returned
# as markdown; wrap the call in knitr::asis_output().
make_lab_people <- function(file = file.path('content', 'lab.csv')) {
  people <- readr::read_csv(file, show_col_types = FALSE)
  sections <- c(
    faculty   = "Faculty",
    postdoc   = "Post-Docs",
    phd       = "Ph.D. Students",
    masters   = "Masters Students",
    undergrad = "Undergraduate Students"
  )
  out <- c()
  for (pos in names(sections)) {
    d <- filter(people, status == "current", position == pos)
    if (nrow(d) > 0) {
      out <- c(out, paste("##", sections[[pos]]), make_lab_group(d))
    }
  }
  alumni <- filter(people, status == "alumni")
  if (nrow(alumni) > 0) {
    out <- c(out, "## Alumni", make_lab_group(alumni))
  }
  return(paste(out, collapse = "\n\n"))
}

make_lab_group <- function(d) {
  return(vapply(split(d, seq_len(nrow(d))), make_lab_person, character(1)))
}

# One card per person, styled by css/lab.css. The ### heading must be the
# first block in the card or pandoc drops the name from the TOC (see the
# note in css/teaching.css); css places the photo back in the left column.
make_lab_person <- function(p) {
  name <- p$name
  if (!is.na(p$name_native)) { name <- glue::glue("{name} ({p$name_native})") }
  if (!is.na(p$credentials)) { name <- glue::glue("{name}, {p$credentials}") }
  # Multiple degrees are separated by "; " in the csv
  meta <- NULL
  if (!is.na(p$degree)) {
    meta <- c(
      "::: {.person-meta}",
      str_replace_all(p$degree, "; ", " &middot; "),
      ":::"
    )
  }
  return(paste(c(
    ":::: {.person-card}",
    glue::glue("### {name} {{#{lab_person_id(p$name)}}}"),
    "::: {.person-photo}",
    glue::glue('<img src="images/lab/{p$image}" alt="{p$name}">'),
    ":::",
    meta,
    p$bio,
    "::::"
  ), collapse = "\n\n"))
}

# Anchor id for a person's card, shared by the cards and the map's click links
lab_person_id <- function(name) {
  slug <- str_replace_all(str_to_lower(name), "[^a-z0-9]+", "-")
  return(paste0("person-", str_replace_all(slug, "^-|-$", "")))
}

# Lab page: interactive globe of where lab members are from. This packs
# the lat / lng and home_* columns of content/lab.csv into the page as json;
# js/lab-map.js draws the globe (d3, orthographic projection) and css/lab.css
# styles it. Hovering a dot shows the person; clicking jumps to their card.
make_lab_map <- function(file = file.path('content', 'lab.csv')) {
  role_labels <- c(
    faculty   = "Faculty",
    postdoc   = "Post-Doc",
    phd       = "Ph.D. Student",
    masters   = "Masters Student",
    undergrad = "Undergraduate Student"
  )
  people <- readr::read_csv(file, show_col_types = FALSE) %>%
    filter(!is.na(lat), !is.na(lng)) %>%
    mutate(
      id = lab_person_id(name),
      # Alumni show their degrees (still "; "-separated, one line each)
      role = ifelse(
        status == "alumni" & !is.na(degree),
        degree,
        unname(role_labels[position])
      ),
      home = ifelse(
        is.na(home_city), home_country, paste0(home_city, ", ", home_country)
      ),
      image = file.path("images", "lab", image)
    ) %>%
    select(name, id, status, role, home, image, lat, lng)

  zoom_button <- function(action, label, text) {
    tags$button(
      type = "button", `data-zoom` = action, `aria-label` = label,
      title = label, text
    )
  }

  return(tagList(
    div(
      class = "lab-map",
      div(
        class = "lab-map-legend",
        span(class = "lab-map-key current"), "Current members",
        span(class = "lab-map-key alumni"), "Alumni"
      ),
      div(
        class = "lab-map-canvas",
        div(
          class = "lab-map-controls",
          zoom_button("in", "Zoom in", "+"),
          zoom_button("out", "Zoom out", HTML("&minus;")),
          zoom_button("reset", "Reset globe", HTML("&#8634;"))
        )
      ),
      tags$script(
        type = "application/json", class = "lab-map-data",
        HTML(jsonlite::toJSON(people))
      )
    ),
    tags$script(src = "https://cdn.jsdelivr.net/npm/d3@7.9.0/dist/d3.min.js"),
    tags$script(
      src = "https://cdn.jsdelivr.net/npm/topojson-client@3.1.0/dist/topojson-client.min.js"
    ),
    tags$script(src = "js/lab-map.js")
  ))
}
