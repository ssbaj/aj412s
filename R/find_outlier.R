# find_outlier() : 이상치(극단치) 찾기 (기존 find_outlier와 rm_outlier를 통합)
#   x가 회귀분석 결과(lm, glm)  : car 패키지의 진단 결과와 Plot
#   x가 벡터 또는 data.frame   : 1.5*IQR 기준의 이상치 판별
#       option = 1 (디폴트) : TRUE(정상) / FALSE(이상치)
#       option = 2          : 이상치의 변수명과 행번호
find_outlier <- function(x, option = 1) {

  if (base::missing(x)) {
    cat("  # 1) 회귀분석 결과에서 이상치 찾기 ----- ", '\n')
    cat("    find_outlier(회귀분석결과) ", '\n')
    cat("  # 2) 숫자 변수에서 이상치를 제외한 데이터 만들기 ----- ", '\n')
    cat("    df_clean <- df[ find_outlier(df$inc) & find_outlier(df$debt), ] ", '\n')
    cat("  # 3) 이상치가 있는 변수명/행번호 출력 ----- ", '\n')
    cat("    find_outlier(df, option=2) ", '\n')
    return(invisible(NULL))
  }

  # 1. 회귀분석 결과인 경우 --------------------------------------------------
  if (inherits(x, "lm")) {
    cat(" \033[1;36m# car패키지의 outlierTest() --------------- \033[0m", '\n')
    test <- car::outlierTest(x)
    print(test)
    cat("    ", '\n')

    cat(" \033[1;36m# car패키지의 influencePlot() --------------- \033[0m ", '\n')
    influence <- car::influencePlot(x)
    print(influence)
    cat("    ", '\n')

    cat(" \033[1;36m# 다음은 Plot을 사용해 극단치를 찾는 방법입니다 \033[0m ", '\n')
    plot(x, which = 1:5)  # 극단치 찾아내기

    return(invisible(list(outlierTest = test, influence = influence)))
  }

  # 2. 벡터 또는 data.frame인 경우 -------------------------------------------
  if (!option %in% c(1, 2)) stop("option은 1 또는 2를 지정하세요.")
  var_name <- deparse(substitute(x))

  # 단일 벡터에 대해 이상치 판별 (정상 = TRUE, 이상치 = FALSE)
  check_vec <- function(vec) {
    if (!is.numeric(vec)) return(rep(TRUE, length(vec)))  # 숫자가 아니면 모두 정상 처리
    Q1 <- stats::quantile(vec, 0.25, na.rm = TRUE)
    Q3 <- stats::quantile(vec, 0.75, na.rm = TRUE)
    iqr <- Q3 - Q1
    as.vector(vec >= (Q1 - 1.5 * iqr) & vec <= (Q3 + 1.5 * iqr))
  }

  if (is.data.frame(x)) {
    result <- as.data.frame(lapply(x, check_vec), optional = TRUE)
    names(result) <- names(x)
    if (option == 1) return(result)
    columns <- result
  } else {
    res <- check_vec(x)
    if (option == 1) return(res)
    columns <- stats::setNames(list(res), var_name)
  }

  # option = 2 : 이상치(FALSE)가 있는 변수명과 행번호
  found <- lapply(seq_along(columns), function(i) {
    rows <- which(!columns[[i]])
    if (length(rows) == 0) return(NULL)
    data.frame(Variable = names(columns)[i], Row_Number = rows)
  })
  found <- do.call(rbind, found)
  if (is.null(found)) return("이상치가 없습니다.")
  found
}
