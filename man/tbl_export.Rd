\name{tbl_export}
\alias{tbl_export}
\title{Xuất bảng ra Word hoặc Excel}
\description{Xuất một hoặc nhiều bảng của des() ra file .docx hoặc .xlsx.}
\usage{
tbl_export(..., file, overwrite = FALSE)
}
\arguments{
\item{...}{Một hoặc nhiều kết quả của des().}
\item{file}{Tên file, đuôi .docx (trang ngang) hoặc .xlsx (mỗi bảng một sheet).}
\item{overwrite}{TRUE: ghi đè file đã có.}
}
\value{Trả về (ẩn) đường dẫn file.}
\examples{
kq <- des(mtcars, c(mpg, wt), by = am, show = FALSE)
\dontrun{
tbl_export(kq, file = "bang.docx")
tbl_export(kq, file = "bang.xlsx")
}
}
