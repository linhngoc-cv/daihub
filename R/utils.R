# Phần dùng chung cho tbl() và des(): in, Knit, xuất file

# In kết quả: view = "html" thì hiện bảng định dạng, còn lại in bảng chữ
print.daihub_tbl <- function(x, ...) {
  if (identical(x$view, "html") && interactive() &&
      requireNamespace("htmltools", quietly = TRUE)) {
    print(htmltools::browsable(htmltools::HTML(x$html)))
  } else {
    print(x$table, row.names = FALSE)
    if (length(x$notes)) cat(x$notes, sep = "\n")
  }
  invisible(x)
}

# Một bảng -> flextable (dùng cho Word, PDF)
as_flex <- function(part) {
  if (!requireNamespace("flextable", quietly = TRUE))
    stop('Cần cài gói: install.packages("flextable")')
  d <- as.data.frame(part$body)
  names(d) <- paste0("c", seq_along(d))
  ft <- flextable::flextable(d)
  ft <- flextable::set_header_labels(ft, values = setNames(as.list(part$header), names(d)))
  for (j in seq_len(ncol(d))) {
    i <- which(part$sig[, j])
    if (length(i)) ft <- flextable::bold(ft, i = i, j = j)
  }
  ft <- flextable::bold(ft, i = which(part$head), j = 1)
  ft <- flextable::padding(ft, i = which(!part$head), j = 1, padding.left = 18)
  ft <- flextable::align(ft, j = seq_len(ncol(d))[-1], align = "right", part = "all")
  if (length(part$notes)) ft <- flextable::add_footer_lines(ft, part$notes)
  if (!is.null(part$title)) ft <- flextable::set_caption(ft, part$title)
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}

knit_print.daihub_tbl <- function(x, ...) {
  if (knitr::is_html_output()) return(knitr::asis_output(paste0("\n\n", x$html, "\n\n")))
  out <- lapply(x$parts, function(p) knitr::knit_print(as_flex(p), ...))
  knitr::asis_output(paste(unlist(out), collapse = "\n\n"),
                     meta = unlist(lapply(out, attr, "knit_meta"), recursive = FALSE))
}

tbl_export <- function(..., file, overwrite = FALSE) {
  res <- lapply(list(...), as_result)
  if (!length(res) || !all(vapply(res, inherits, TRUE, "daihub_tbl")))
    stop("Đưa vào kết quả của tbl() hoặc des(), ví dụ tbl_export(kq1, kq2, file = \"bang.docx\")")
  if (file.exists(file) && !overwrite)
    stop("File đã tồn tại. Thêm overwrite = TRUE để ghi đè.")
  parts <- unlist(lapply(res, `[[`, "parts"), recursive = FALSE)
  ext <- tolower(tools::file_ext(file))
  if (ext == "docx") {
    if (!requireNamespace("officer", quietly = TRUE) ||
        !requireNamespace("flextable", quietly = TRUE))
      stop('Cần cài gói: install.packages(c("flextable", "officer"))')
    flextable::save_as_docx(values = lapply(parts, as_flex), path = file,
      pr_section = officer::prop_section(
        page_size = officer::page_size(orient = "landscape")))
  } else if (ext == "xlsx") {
    if (!requireNamespace("openxlsx", quietly = TRUE))
      stop('Cần cài gói: install.packages("openxlsx")')
    wb <- openxlsx::createWorkbook()
    openxlsx::modifyBaseFont(wb, fontName = "Times New Roman", fontSize = 11)
    bold <- openxlsx::createStyle(textDecoration = "bold")
    top <- openxlsx::createStyle(textDecoration = "bold", wrapText = TRUE,
                                 border = "TopBottom")
    for (k in seq_along(parts)) {
      p <- parts[[k]]; sh <- paste("Bang", k)
      openxlsx::addWorksheet(wb, sh)
      start <- 1
      if (!is.null(p$title)) {
        openxlsx::writeData(wb, sh, p$title)
        openxlsx::addStyle(wb, sh, bold, rows = 1, cols = 1)
        start <- 3
      }
      nc <- length(p$header)
      openxlsx::writeData(wb, sh, t(p$header), startRow = start, colNames = FALSE)
      openxlsx::writeData(wb, sh, as.data.frame(p$body), startRow = start + 1, colNames = FALSE)
      openxlsx::addStyle(wb, sh, top, rows = start, cols = seq_len(nc), gridExpand = TRUE)
      hit <- which(p$sig | (col(p$sig) == 1 & p$head), arr.ind = TRUE)
      if (nrow(hit))
        openxlsx::addStyle(wb, sh, bold, rows = start + hit[, 1], cols = hit[, 2])
      if (length(p$notes))
        openxlsx::writeData(wb, sh, p$notes, startRow = start + nrow(p$body) + 2)
      openxlsx::setColWidths(wb, sh, cols = seq_len(nc), widths = c(32, rep(22, nc - 1)))
    }
    openxlsx::saveWorkbook(wb, file, overwrite = overwrite)
  } else stop("file phải có đuôi .docx hoặc .xlsx")
  invisible(file)
}

# Data frame từ des(view = "data") -> dạng kết quả dùng chung
as_result <- function(x) {
  if (!inherits(x, "daihub_df")) return(x)
  parts <- attr(x, "parts"); html <- attr(x, "html")
  if (is.null(parts)) {          # đã cắt dòng/cột: xuất đúng phần còn lại
    body <- unname(as.matrix(as.data.frame(x)))
    parts <- list(list(header = names(x), body = body,
                       sig = matrix(FALSE, nrow(body), ncol(body)),
                       head = rep(FALSE, nrow(body)), notes = NULL, title = NULL))
  }
  structure(list(table = as.data.frame(x), html = html, parts = parts),
            class = "daihub_tbl")
}

print.daihub_df <- function(x, ...) {
  print.data.frame(x, row.names = FALSE)
  invisible(x)
}

knit_print.daihub_df <- function(x, ...) {
  if (is.null(attr(x, "parts")))
    return(knitr::knit_print(knitr::kable(as.data.frame(x))))
  knit_print.daihub_tbl(as_result(x), ...)
}
