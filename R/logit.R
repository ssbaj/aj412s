logit <- function(formula, data, subset) {
  # subset을 적용한 데이터 생성
  # data 안의 변수명으로 평가 (예: subset=(age<=5 & edu<=4)); df$age 형태도 그대로 동작
  if (missing(subset)) {
    data_subset <- data
  } else {
    r <- eval(substitute(subset), data, parent.frame())
    data_subset <- data[r & !is.na(r), , drop = FALSE]
  }
  # 로지스틱 회귀 모델 적합
  suppressPackageStartupMessages(library("gmodels"))
  RE_Logit <- glm(formula, data = data_subset, family = binomial(link='logit'))
  return(RE_Logit)
}

