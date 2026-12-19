# delrow22.R
# 사용법:
#   source("delrow22.R")
#   df2 <- delrow22(df, c(1:3)) # df는 그대로 두고, 1~3행을 뺀 새 data.frame을 df2에 저장
#   df2 <- delrow22(df, 3)
#
# 해당 행을 삭제한 data.frame을 반환하고 행 이름을 1번부터 다시 매긴다 (원본 df는 변경되지 않음).

delrow22 <- function(df, rows) {

if (base::missing(df)) {
cat(" \033[1;31m# Original 명령문 ---------- \033[0m", '\n' )
cat(" \033[1;32m  new_df <- df[ -3 , ] \033[0m", '\n' )
cat(" \033[1;32m  new_df <- df[ -c(3, 5, 8) , ] \033[0m", '\n' )
cat(" \033[1;32m   \033[0m", '\n' )
cat(" \033[1;32m  To delete rows from data set, use following command  \033[0m", '\n' )
cat(" \033[1;31m# delrow 명령문 ---------- \033[0m", '\n' )
cat(" \033[1;32m  new_df <- delrow22(df, 3)  \033[0m", '\n' )
cat(" \033[1;32m  new_df <- delrow22(df, c(3, 5, 8) ) \033[0m", '\n' )
return( invisible(NULL) )  }


  dname <- deparse(substitute(df))[1]
  stopifnot(is.data.frame(df), is.numeric(rows), length(rows) > 0)

  rows <- sort(unique(as.integer(rows)))
  if (any(rows < 1 | rows > nrow(df)))
    stop(sprintf("행번호는 1 ~ %d 범위여야 합니다.", nrow(df)))

  idx <- if (length(rows) == 1) as.character(rows)
         else sprintf("c(%s)", paste(rows, collapse = ", "))
  # cat(sprintf("  new_df <- %s[-%s, , drop = FALSE]; rownames(new_df) <- NULL", dname, idx), "\n")

  # 원본 df는 바꾸지 않고, 행을 삭제한 새 data.frame을 반환한다
  out <- df[-rows, , drop = FALSE]
  rownames(out) <- NULL
  out
}
