# Pictures of every widget in two rendered folders of HTML pages, side by side.
# Run from the repository root with the recipe `qa-compare`: <before> <after> <output>.
# The output holds one sheet for each page, `<page>.html`, and `summary.csv`:
# one row for each widget, and whether the two pictures are the same file.
library(chromote)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) {
  stop("Supply two folders of rendered pages and an output directory.")
}
folders <- c(before = args[[1L]], after = args[[2L]])
folders[] <- normalizePath(folders, mustWork = TRUE)
dir.create(args[[3L]], recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(args[[3L]], mustWork = TRUE)
pages <- Reduce(intersect, lapply(folders, list.files, pattern = "[.]html$"))
if (length(pages) == 0L) {
  stop("The two folders must hold pages of the same names.")
}

# A 3D chart draws with WebGL, and a page loads its map data from its folder.
set_chrome_args(c(
  default_chrome_args(),
  "--enable-unsafe-swiftshader",
  "--allow-file-access-from-files"
))

#' Picture every visible widget of one page
#'
#' @param page Character: File name of the page.
#' @param side Character \{"before", "after"\}: Folder of the page.
#' @return Character: File names of the pictures, NA for a hidden widget.
#' @noRd
shoot <- function(page, side) {
  b <- ChromoteSession$new(width = 1300, height = 1000)
  on.exit(b$close())
  loaded <- b$Page$loadEventFired(wait_ = FALSE)
  b$Page$navigate(paste0("file://", file.path(folders[[side]], page)))
  b$wait_for(loaded)
  value <- function(js) b$Runtime$evaluate(js)[["result"]][["value"]]
  n <- value(
    "window.widgets = [...document.querySelectorAll('.html-widget')]; widgets.length"
  )
  name <- tools::file_path_sans_ext(page)
  vapply(
    seq_len(n),
    function(i) {
      at <- sprintf("widgets[%d]", i - 1L)
      if (!isTRUE(value(paste0(at, ".checkVisibility()")))) {
        return(NA_character_)
      }
      value(paste0(
        at,
        ".scrollIntoView({ block: 'center', behavior: 'instant' }); 0"
      ))
      # The entrance of the marks ends within a second.
      Sys.sleep(1.3)
      # The clip of a picture counts from the top of the page, and the box of an
      # element from the top of the window.
      box <- jsonlite::fromJSON(value(sprintf(
        "(() => { const b = %s.getBoundingClientRect(); return JSON.stringify([b.x + scrollX, b.y + scrollY, b.width, b.height]); })()",
        at
      )))
      picture <- b$Page$captureScreenshot(
        clip = list(
          x = box[[1L]],
          y = box[[2L]],
          width = box[[3L]],
          height = box[[4L]],
          scale = 1
        )
      )
      file <- sprintf("%s-%02d-%s.png", name, i, side)
      writeBin(jsonlite::base64_dec(picture[["data"]]), file.path(out, file))
      file
    },
    character(1L)
  )
}

rows <- lapply(pages, function(page) {
  shots <- lapply(names(folders), function(side) shoot(page, side))
  n <- max(lengths(shots))
  if (n == 0L) {
    return(NULL)
  }
  shots <- lapply(shots, `length<-`, n)
  sums <- lapply(shots, function(x) {
    unname(tools::md5sum(ifelse(is.na(x), "", file.path(out, x))))
  })
  image <- function(x) {
    ifelse(is.na(x), "none", sprintf('<img src="%s" width="100%%">', x))
  }
  writeLines(
    c(
      "<!doctype html><meta charset='utf-8'>",
      sprintf("<title>%s</title>", page),
      "<table width='100%'><tr><th></th><th width='48%'>Before</th><th width='48%'>After</th></tr>",
      sprintf(
        "<tr><td>%d</td><td>%s</td><td>%s</td></tr>",
        seq_len(n),
        image(shots[[1L]]),
        image(shots[[2L]])
      ),
      "</table>"
    ),
    file.path(out, page)
  )
  data.frame(
    page = page,
    widget = seq_len(n),
    before = shots[[1L]],
    after = shots[[2L]],
    is_same = (sums[[1L]] == sums[[2L]]) %in% TRUE
  )
})
rows <- do.call(rbind, rows)
utils::write.csv(rows, file.path(out, "summary.csv"), row.names = FALSE)
message(sprintf(
  "%d widgets on %d pages, %d of them drawn the same.",
  nrow(rows),
  length(unique(rows[["page"]])),
  sum(rows[["is_same"]])
))
