\name{find_outlier}
\alias{find_outlier}
\title{find_outlier}
\usage{
find_outlier(x, option = 1)
}
\arguments{
\item{x}{회귀분석 결과(lm, glm), 숫자 벡터 또는 data.frame}
\item{option}{벡터와 data.frame에 적용. 1 = TRUE(정상)/FALSE(이상치), 2 = 이상치의 변수명과 행번호}
}
\description{
이상치(극단치)를 찾는다.

x가 회귀분석 결과이면 car 패키지의 outlierTest(), influencePlot()과 진단 Plot을 보여준다.

x가 벡터 또는 data.frame이면 제1사분위수(Q1)와 제3사분위수(Q3)의 차이인 사분위범위(IQR)를 이용해,
Q1 - 1.5*IQR 보다 작거나 Q3 + 1.5*IQR 보다 큰 값을 이상치로 판별한다.
숫자가 아닌 변수는 모두 정상으로 처리한다.
}
\examples{

df <- data.frame(
  index = c(1,2,3,4,5),
  varA = c(1,2,3,4,55),
  varB = c(43,5,6,7,9)
)

find_outlier(df$varA)
find_outlier(df$varA, option = 2)
find_outlier(df, option = 2)

# 이상치를 제외한 데이터
df_clean <- df[ find_outlier(df$varA) & find_outlier(df$varB), ]

# 회귀분석결과에서 이상치인 레코드 찾기
\dontrun{
  회귀분석결과 <- lm(debt ~ inc, data = BasicData)
  find_outlier(회귀분석결과)
}

}
