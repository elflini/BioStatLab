# CSV export regression checks; run after installation.
library(BioStatLab)
(function() {
  output <- tempfile(fileext=".csv")
  on.exit(unlink(output), add=TRUE)
  x <- data.frame(Section=c("상관분석", "회귀분석", "생존분석"),
                  H0=c("ρ = 0", "β = 0", "HR = 1"),
                  H1=c("ρ ≠ 0", "β ≠ 0", "HR ≠ 1"),
                  P_value=c(1.3373745e-12, 0.05, NA_real_),
                  Decision=c("귀무가설 기각", "귀무가설 기각 못함", NA_character_),
                  Interpretation=c('한글, "인용"', "두 줄\n설명", "α ≤ 0.05"),
                  stringsAsFactors=FALSE, check.names=FALSE)
  names(x)[1] <- "분석 영역"
  # Force at least two binary-copy chunks, including non-ASCII text.
  x <- x[rep(seq_len(nrow(x)), 1000L),,drop=FALSE]
  rownames(x) <- NULL
  BioStatLab:::lab_write_csv(output, x)
  bytes <- readBin(output, "raw", n=file.info(output)$size)
  stopifnot(length(bytes)>65536L,
            identical(bytes[1:3], as.raw(c(239,187,191))),
            !identical(bytes[4:6], as.raw(c(239,187,191))))
  # Decode the payload explicitly, removing the BOM independent of OS locale.
  payload <- rawToChar(bytes[-(1:3)])
  Encoding(payload) <- "UTF-8"
  y <- utils::read.csv(text=payload, encoding="UTF-8", check.names=FALSE,
                       stringsAsFactors=FALSE, na.strings="", blank.lines.skip=FALSE)
  stopifnot(identical(enc2utf8(names(x)),enc2utf8(names(y))), nrow(x)==nrow(y),
            isTRUE(all.equal(x$P_value,y$P_value,tolerance=1e-15)))
  for (nm in names(x)[vapply(x,is.character,logical(1))]) {
    stopifnot(identical(enc2utf8(x[[nm]]),enc2utf8(y[[nm]])))
  }
  # Also verify a standard file import using R's BOM-aware encoding.
  z <- utils::read.csv(output, fileEncoding="UTF-8-BOM", check.names=FALSE,
                       stringsAsFactors=FALSE, na.strings="")
  stopifnot(nrow(z)==nrow(x), isTRUE(all.equal(z$P_value,x$P_value)))
  cat("UTF-8 BOM CSV checks passed.\n")
})()
