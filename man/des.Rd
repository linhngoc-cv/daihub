\name{des}
\alias{des}
\title{Describe categorical and continuous variables}
\description{Tables of frequencies, percentages and summary statistics, overall or by group.}
\usage{
des(data, include, by = NULL, lang = c("vi", "en"), merge = TRUE,
    digit = 1, missing = TRUE, percent = c("col", "row", "cell"),
    overall = "first", rvrow = NULL, rvcol = FALSE, name = FALSE,
    show = TRUE, view = c("data", "html"))
}
\arguments{
\item{data}{A data frame.}
\item{include}{Variables to describe, with or without quotation marks. Without a prefix, the type is detected automatically: numeric variables are summarized as mean (SD), other variables as n (\%). Prefixes: \code{b.variable} treats a variable as categorical (for example, codes 0 and 1); \code{c.variable} gives mean (SD); \code{q.variable} gives median (Q1; Q3); \code{f.variable} gives mean (SD), median (Q1; Q3), minimum and maximum.}
\item{by}{Optional grouping variable (one variable). Rows with a missing value in this variable are excluded.}
\item{lang}{Table language: "vi" (Vietnamese, comma as decimal mark; default) or "en" (English, point as decimal mark).}
\item{merge}{TRUE (default): statistics share one column, such as n (\%) or mean (SD). FALSE: each statistic has its own column, returned as numbers; for continuous variables, the n column is the number of non-missing values.}
\item{digit}{Number of decimal places for descriptive statistics.}
\item{missing}{TRUE (default): show a "Missing" row. Percentages of categorical variables include missing values in the denominator; for continuous variables only the number of missing values is shown. FALSE: no "Missing" row, percentages exclude missing values, and the number of missing values per variable is given in a footnote.}
\item{percent}{Type of percentage when \code{by} is used: "col" (column, default), "row" (row) or "cell" (whole table).}
\item{overall}{Position of the overall column when \code{by} is used: "first" (default), "last" or "none". TRUE and FALSE are also accepted.}
\item{rvrow}{Categorical variables whose level order is reversed: NULL (none, default), a variable name, \code{c(...)} of names, or TRUE (all).}
\item{rvcol}{TRUE: reverse the order of the group columns of \code{by}.}
\item{name}{TRUE: show the variable name next to its label.}
\item{show}{FALSE: return the result without printing it.}
\item{view}{"data" (default): return a data frame. "html": return a list (table, notes, html). In both cases the formatted table is displayed when printed.}
}
\value{A data frame or a list, depending on \code{view}. Use \code{tbl_export()} to export to Word or Excel.}
\examples{
d <- mtcars
d$gear <- factor(d$gear)

# One column
des(d, c(gear, b.am, mpg, q.wt))

# Separate columns, by group
k <- des(d, c(gear, f.mpg), by = am, merge = FALSE)
str(k)

# Reversed level order, English table
des(d, c(gear, mpg), rvrow = gear, lang = "en", view = "html")
}
