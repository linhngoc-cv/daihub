# daihub::des(): mô tả biến định tính và định lượng
des <- function(data,
                include,
                by = NULL,
                lang = c("en", "vi"),
                merge = TRUE,
                digit = 1,
                missing = TRUE,
                percent = c("col", "row", "cell"),
                overall = "first",
                rvrow = NULL,
                rvcol = FALSE,
                name = FALSE,
                show = TRUE,
                view = c("data", "html")) {
  lang <- match.arg(lang); view <- match.arg(view)
  percent <- match.arg(percent)
  if (!isTRUE(missing) && !isFALSE(missing)) stop("missing chỉ nhận TRUE hoặc FALSE")
  if (isTRUE(overall)) overall <- "first"
  if (isFALSE(overall)) overall <- "none"
  overall <- match.arg(overall, c("first", "last", "none"))
  data <- as.data.frame(data)
  separate <- !merge
  L <- function(vi, en) if (lang == "vi") vi else en

  # Tên biến viết có hoặc không có ngoặc kép
  env <- parent.frame()
  strip <- function(s) sub("^(c|q|f|b[0-9]*)\\.", "", s)
  to_names <- function(e) {
    if (is.null(e) || is.character(e)) return(e)
    if (is.call(e) && identical(e[[1]], as.name("c")))
      return(unlist(lapply(as.list(e)[-1], to_names)))
    if (is.symbol(e)) {
      s <- as.character(e)
      if (s %in% names(data) || strip(s) %in% names(data)) return(s)
      if (exists(s, envir = env)) {
        val <- get(s, envir = env)
        if (!is.function(val)) return(val)
      }
      return(s)
    }
    eval(e, env)
  }
  include <- to_names(substitute(include))
  by <- to_names(substitute(by))
  rvrow <- to_names(substitute(rvrow))

  pre <- ifelse(include %in% names(data) | !grepl("^(c|q|f|b[0-9]*)\\.", include), "",
                substr(include, 1, 1))
  vn <- ifelse(pre == "", include, strip(include))
  absent <- setdiff(c(vn, by), names(data))
  if (length(absent)) stop("Không có biến: ", paste(absent, collapse = ", "))
  label <- function(v) {
    l <- attr(data[[v]], "label", exact = TRUE)
    l <- if (is.null(l)) v else as.character(l)[1]
    if (name && l != v) paste0(l, " (", v, ")") else l
  }
  # Biến có nhãn (SPSS/Stata): giá trị chưa gắn nhãn vẫn được giữ lại
  as_cat <- function(x) {
    labs <- attr(x, "labels")
    if (inherits(x, "haven_labelled") && !is.null(labs)) {
      val <- as.vector(unclass(x))
      lv <- sort(unique(c(unname(labs), val[!is.na(val)])))
      txt <- names(labs)[match(lv, labs)]
      x <- factor(val, levels = lv, labels = ifelse(is.na(txt), as.character(lv), txt))
    }
    droplevels(factor(x, ordered = FALSE))
  }
  is_num <- function(i) pre[i] != "b" && (pre[i] != "" ||
    (is.numeric(data[[vn[i]]]) && !inherits(data[[vn[i]]], "haven_labelled")))
  type <- vapply(seq_along(vn), function(i) {
    if (!is_num(i)) return("cat")
    if (!is.numeric(data[[vn[i]]])) stop(vn[i], " không phải biến số")
    if (pre[i] == "") "c" else pre[i]
  }, "")

  dm <- L(",", "."); bm <- L(".", ",")
  num <- function(v) ifelse(is.na(v), "",
    formatC(v, format = "f", digits = digit, decimal.mark = dm, big.mark = bm))
  int <- function(n) formatC(n, format = "d", big.mark = bm, decimal.mark = dm)

  # Các khối cột: toàn bộ mẫu và từng nhóm
  keep <- seq_len(nrow(data)); groups <- NULL; by_var <- NULL
  if (!is.null(by)) {
    by_var <- as_cat(data[[by]])
    keep <- which(!is.na(by_var)); by_var <- by_var[keep]
    groups <- if (rvcol) rev(levels(by_var)) else levels(by_var)
  }
  blocks <- as.list(groups)
  if (is.null(by) || overall == "first") blocks <- c(list(NULL), blocks)
  else if (overall == "last") blocks <- c(blocks, list(NULL))
  in_block <- lapply(blocks, function(g)
    if (is.null(g)) rep(TRUE, length(keep)) else by_var == g)
  block_name <- vapply(seq_along(blocks), function(k) {
    head <- if (is.null(blocks[[k]])) L("Chung", "Overall") else
      paste0(label(by), ": ", blocks[[k]])
    paste0(head, " (n = ", int(sum(in_block[[k]])), ")")
  }, "")

  # Cột thống kê cần hiển thị
  stats <- if (!separate) "all" else c(
    "n",
    if (any(type == "cat")) "pct",
    if (any(type %in% c("c", "f"))) c("mean", "sd"),
    if (any(type %in% c("q", "f"))) c("median", "q1", "q3"),
    if (any(type == "f")) c("min", "max"))
  stat_name <- c(all = "", n = "n", pct = "%", mean = L("TB", "Mean"),
                 sd = L("ĐLC", "SD"), median = L("Trung vị", "Median"),
                 q1 = "Q1", q3 = "Q3", min = "Min", max = "Max")[stats]

  blank <- setNames(rep("", length(stats)), stats)

  cat_cell <- function(n, d) {
    p <- num(if (d) 100 * n / d else 0)
    out <- blank
    if (separate) { out["n"] <- int(n); out["pct"] <- p }
    else out["all"] <- paste0(int(n), " (", p, ")")
    out
  }
  num_cell <- function(x, t) {
    x <- x[is.finite(x)]
    out <- blank
    if (separate) out["n"] <- int(length(x))
    if (!length(x)) return(out)
    q <- quantile(x, c(.25, .75), names = FALSE)
    sdx <- if (length(x) > 1) sd(x) else NA
    ms <- paste0(num(mean(x)), if (!is.na(sdx)) paste0(" (", num(sdx), ")"))
    md <- paste0(num(median(x)), " (", num(q[1]), "; ", num(q[2]), ")")
    if (!separate) {
      out["all"] <- switch(t, c = ms, q = md,
        f = paste0(ms, " | ", md, " | ", num(min(x)), "; ", num(max(x))))
      return(out)
    }
    if (t %in% c("c", "f")) { out["mean"] <- num(mean(x)); out["sd"] <- num(sdx) }
    if (t %in% c("q", "f")) { out["median"] <- num(median(x)); out["q1"] <- num(q[1]); out["q3"] <- num(q[2]) }
    if (t == "f") { out["min"] <- num(min(x)); out["max"] <- num(max(x)) }
    out
  }

  labels <- character(); head_row <- logical(); cells <- list()
  add <- function(lab, is_head, values) {
    labels <<- c(labels, lab); head_row <<- c(head_row, is_head)
    cells[[length(cells) + 1]] <<- unlist(values, use.names = FALSE)
  }
  # base: những người được tính vào mẫu số
  count <- function(sel, base) lapply(seq_along(blocks), function(k) {
    n <- sum(sel & in_block[[k]])
    d <- if (is.null(blocks[[k]])) sum(base) else switch(percent,
      col = sum(base & in_block[[k]]), row = sum(sel), cell = sum(base))
    cat_cell(n, d)
  })
  for (i in seq_along(vn)) {
    v <- vn[i]
    if (type[i] != "cat") {
      x <- as.numeric(data[[v]])[keep]
      add(label(v), TRUE, lapply(in_block, function(s) num_cell(x[s], type[i])))
      na <- !is.finite(x)
      if (missing && any(na))   # biến định lượng: chỉ ghi số lượng thiếu
        add(L("Thiếu", "Missing"), FALSE, lapply(in_block, function(s) {
          out <- blank; out[if (separate) "n" else "all"] <- int(sum(na & s)); out
        }))
      next
    }
    x <- as_cat(data[[v]][keep])
    add(label(v), TRUE, rep(list(blank), length(blocks)))
    lv <- levels(x)
    if (isTRUE(rvrow) || v %in% rvrow) lv <- rev(lv)
    # missing = TRUE: mẫu số gồm cả giá trị thiếu; FALSE: chỉ người có dữ liệu
    base <- if (missing) rep(TRUE, length(x)) else !is.na(x)
    for (l in lv) add(l, FALSE, count(!is.na(x) & x == l, base))
    if (missing && anyNA(x))
      add(L("Thiếu", "Missing"), FALSE, count(is.na(x), base))
  }

  M <- do.call(rbind, cells)
  group <- rep(block_name, each = length(stats))
  sub_head <- rep(unname(stat_name), length(blocks))
  char <- L("Đặc điểm", "Characteristic")
  flat <- if (separate) paste0(group, " | ", sub_head) else group
  header <- c(char, flat)
  body <- cbind(labels, M); dimnames(body) <- NULL
  out <- as.data.frame(body); names(out) <- make.unique(header)
  # Tách cột: dữ liệu trả về là số (bảng HTML/Word vẫn định dạng theo lang)
  if (separate) out[-1] <- lapply(out[-1], function(z)
    as.numeric(sub(dm, ".", gsub(bm, "", z, fixed = TRUE), fixed = TRUE)))

  notes <- paste(c(
    if (any(type == "cat")) L("Biến định tính: n (%).", "Categorical: n (%)."),
    if (any(type %in% c("c", "f"))) L("Biến định lượng: trung bình (ĐLC).", "Continuous: mean (SD)."),
    if (any(type %in% c("q", "f"))) L("Trung vị (IQR).", "Median (IQR)."),
    if (any(type == "f")) "Min; Max."), collapse = " ")

  if (!missing) {
    n_miss <- vapply(seq_along(vn), function(i) {
      x <- data[[vn[i]]][keep]
      as.integer(sum(if (type[i] == "cat") is.na(x) else !is.finite(x)))
    }, 1L)
    has <- which(n_miss > 0)
    if (length(has)) notes <- paste0(notes, " ", L("Số liệu thiếu (không tính): ", "Missing (excluded): "),
      paste0(vapply(vn[has], label, ""), ": ", int(n_miss[has]), collapse = "; "), ".")
  }

  esc <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s)))
  th <- function(s, extra = "") paste0("<th", extra, " style='padding:5px 9px'>", esc(s), "</th>")
  top <- if (separate) paste0(
    "<tr><th rowspan='2' style='padding:5px 9px'>", esc(char), "</th>",
    paste0(vapply(block_name, th, "", paste0(" colspan='", length(stats), "'")), collapse = ""),
    "</tr><tr style='border-bottom:2px solid'>",
    paste0(vapply(sub_head, th, ""), collapse = ""), "</tr>")
  else paste0("<tr style='border-bottom:2px solid'>",
              paste0(vapply(header, th, ""), collapse = ""), "</tr>")
  rows <- vapply(seq_along(labels), function(i) {
    sty <- paste0("padding:3px 9px;text-align:", c("left", rep("right", ncol(M))))
    if (head_row[i]) sty[1] <- paste0(sty[1], ";font-weight:bold")
    else sty[1] <- paste0(sty[1], ";padding-left:28px")
    paste0("<tr", if (head_row[i]) " style='border-top:1px solid #999'", ">",
           paste0("<td style='", sty, "'>", esc(body[i, ]), "</td>", collapse = ""), "</tr>")
  }, "")
  html <- paste0("<meta charset='utf-8'><table style='border-collapse:collapse;",
    "font-family:\"Times New Roman\",serif;border-top:2px solid;border-bottom:2px solid'>",
    top, paste(rows, collapse = ""), "</table><p style='font-size:12px'>", esc(notes), "</p>")

  # Cùng kiểu kết quả với tbl() nên Knit và tbl_export() dùng được
  part <- list(header = header, body = body, sig = matrix(FALSE, nrow(body), ncol(body)),
               head = head_row, notes = notes, title = NULL)
  # view = "data": data frame; view = "html": list. Cả hai đều in ra bảng HTML
  res <- if (view == "data")
    structure(out, class = c("daihub_des", "daihub_df", "data.frame"),
              html = html, parts = list(part))
  else
    structure(list(table = out, notes = notes, html = html, parts = list(part)),
              class = c("daihub_des", "daihub_tbl"))
  # Không tự mở tab: gọi trực tiếp thì hiện dưới code, gán vào biến thì im lặng
  if (show) res else invisible(res)
}

# In kết quả des(): luôn hiện bảng HTML (cả view = "data" và "html")
print.daihub_des <- function(x, ...) {
  df <- is.data.frame(x)
  html <- if (df) attr(x, "html") else x$html
  if (interactive() && !is.null(html) && requireNamespace("htmltools", quietly = TRUE))
    print(htmltools::browsable(htmltools::HTML(html)))
  else print.data.frame(if (df) x else x$table, row.names = FALSE)
  invisible(x)
}
