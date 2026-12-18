rm_comma <- function(x) {

if (base::missing(x)) {
	cat("  # 숫자 변수에 있는 콤마 제거 후 변수를 numeric으로 지정 ----- ", '\n')
	cat("    df$asset <- rm_comma(df$asset) ", '\n')
	return( cat("   ", '\n') )
}

  # 콤마 제거 후 numeric 변환
  out <- as.numeric(gsub(",", "", x))

  # 변환 결과 확인 (원래 NA가 아닌데 NA가 된 경우만 경고)
  if (any(is.na(out) & !is.na(x))) {
    warning("변수 변환 중 NA가 발생했습니다. 숫자가 아닌 값이 포함되어 있을 수 있습니다.")
  }

  return(out)
}
