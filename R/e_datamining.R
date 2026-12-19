# e_datamining() : 데이터마이닝 R 명령문을 팝업창에서 한 주제씩 설명
#   왼쪽: 설명과 명령문(수정 가능), 오른쪽: 실행 결과.  Ctrl+Enter : 실행(선택한 부분이 있으면 그 부분만)
#   Alt+←/→ : 이전/다음 설명
e_datamining <- function(explaining = 0) {

  if (explaining != 0) return(invisible(NULL))

  # page(제목, 설명, 명령문)
  page <- function(title, explain, code) list(title = title, explain = explain, code = code)

  pages <- list(

  page("패키지 설치",
r"---(GitHub에 올려 둔 패키지를 설치합니다.
devtools 패키지의 install_github() 함수에 '계정/저장소' 이름을 지정합니다.)---",
r"---(devtools::install_github('ssbaj/aj412s')

# 또는... 
remotes::install_github('ssbaj/aj412s', force=T)

remotes::install_github('ssbaj/dfsclass', force=T))---"),


  page("Working folder 위치 확인/지정",
r"---(Working folder는 csv파일, xlsx 파일을 읽고 저장하는 기본 폴더입니다.
getwd()로 현재 위치를 확인하고, setwd()로 바꾸며, list.files()로 파일 목록을 봅니다.
mydir()로 작업 폴더를 확인하고 변경할 수 있습니다)---",
r"---(getwd()               # 현재 working folder 위치
setwd('c:/users/ajou/downloads')    # working folder 지정
list.files()          # working folder의 파일 리스트

#또는,
mydir() )---"),

  page("화면 출력: max.print=99999 & 화면 출력의 저장: sink()",
r"---(sink('파일명')을 실행하면 이후의 콘솔 출력이 화면 대신 파일에 저장됩니다.
저장을 끝내려면 인수 없이 sink()를 한 번 더 실행합니다.)---",
r"---(
library(aj412s)
# df<-files22()

# aj412s의 내장데이터
# BasicData, StudyExhaust, icecream, apt, AccountBalance, KoreaMacro
# interestf, line_ggplot_example, same_addr_apt, zulke

# dfsclass의 내장데이터
# 설치 remotes::install_github('ssbaj/dfsclass', force=T)
# df06 (df06_mdis_house_finance18) - 가계금융
# df10 (df10_housing_status22) - 주택
# df11 (df11_mdis_donation18)  - 기부
# df23 (df23_Law) - 법안 통과여부
# df5 (df05_titanic)                     
# df7 (df07_caffe)                       
# df8 (df08_industry17)                  
# df9 (df09_travel22)                   

df<-BasicData

# 화면의 데이터 출력을 늘리는 명령문
options(max.print = 999)   # 충분히 큰 값으로 설정
print(df)

# 또는... 
print(df, max=999)

# 화면 내용의 저장 ...
sink('결과저장.txt')
# ... 화면 스크롤 ...
sink()

# 기본 plot
plot(df$inc, df$expend, type='p', pch=16, col='blue')
par(new=T)
plot(df$inc, df$expend, type='l', col='red')

# 또는... 
library(aj412s)
plot22(df, inc, expend, type='p', pch=16, col='blue', new=T)
plot22(df, inc, expend, type='l', col='red')
)---"),

  page("변수값 종류 확인: unique()",
r"---(unique()는 변수에 들어 있는 서로 다른 값을 한 번씩만 보여줍니다.
코딩 오류나 미싱데이터(NA)가 있는지 확인할 때 유용합니다.)---",
r"---(library(aj412s)
df<-BasicData
unique(df$conv)
)---"),

  page("벡터 만들기",
r"---(벡터는 같은 속성의 값을 한 줄로 묶은 R의 기본 자료형입니다.
c()는 값을 결합하고, rep()는 반복하며, seq()는 일정한 간격의 수열을 만듭니다.
mydata[mydata>3]처럼 대괄호에 조건을 넣으면 조건에 맞는 값만 골라냅니다.)---",
r"---(x1 <- c(1:10, 14, 21:24)
x2 <- rep(8, 5)
x3 <- rep(1:3, 2)

mydata <- seq(1, 10, 0.5)
mydata[mydata>3] )---"),

  page("Sequence data 만들기",
r"---(seq(시작값, 끝값, 간격)으로 수열을 만듭니다.
자료수가 n개가 되게 하려면 간격을 (끝값-시작값)/(n-1)로 지정합니다.)---",
r"---(# 처음 숫자는 100, 마지막 숫자는 200, 총 자료수는 20개인 자료
my_seq_data <- seq(100, 200, (200-100)/(20-1))
length(my_seq_data)

)---"),

  page("Repeat data 만들기",
r"---(rep(벡터, 횟수)는 벡터 전체를 지정한 횟수만큼 반복합니다.)---",
r"---(# seq(1:5)을 3회 반복한 자료
rep(seq(1:5), 3))---"),

  page("data.frame 만들기",
r"---(data.frame은 행(관측치)과 열(변수)로 구성된 표 형태의 자료입니다.
set.seed()를 지정하면 sample()의 난수 결과를 똑같이 다시 만들 수 있습니다.)---",
r"---(set.seed(123)  # 재현 가능하게
df <- data.frame(
  id    = 1:5,
  brand = sample(c('KIA', 'HD', 'Toyota'), size = 5, replace = TRUE),
  conv  = sample(1:5, size = 5, replace = TRUE)
  ))---"),

  page("for 문: R vs Python",
r"---(for 문은 지정한 범위만큼 명령을 반복합니다.
R의 1:10은 10을 포함하지만, Python의 range(1, 11)은 11을 포함하지 않습니다.
Python은 중괄호 대신 들여쓰기로 반복 구간을 구분합니다.)---",
r"---(# R 명령문

j<-0
for(i in 1:10) { 
  j <- i + j
  j <- round((j*10 + rnorm(1)*0), 0)
  cat('  - 홀짝게임 숫자: ', j, '\n') 

  if (j %% 2 == 0) {
     print("짝수")
       } else {
    print("홀수")
       }
}

# Python 명령문
# for i in range(1, 11):
#     print(i, 'hellow', 'world', '\n'))---"),

  page("csv 파일을 data.frame으로 로딩",
r"---(csv 파일을 읽으면 data.frame이 됩니다.
기본 함수 read.csv() 또는 opencsv()를 사용합니다.
skip에는 파일 앞부분에서 건너뛸 줄 수를 지정합니다.)---",
r"---(df<-read.csv('파일명.csv') # 또는

library(aj412s)
df<-opencsv(파일명.csv, header=T, skip=number of skipped lines)

# 또는...
# df<-files22()

df<-data.frame(df) # 데이터 조작 오류 방지를 위해 ...

)---"),

  page("xlsx/xls 파일을 data.frame으로 로딩",
r"---(엑셀 파일은 readxl 패키지의 read_excel() 또는 openxlsx()로 읽습니다.
skip은 건너뛸 줄 수, sheet는 읽을 시트 번호입니다.)---",
r"---(library(readxl)
df <- read_excel('파일명.xlsx', skip=number of skipped lines,
      col_names = header, sheet=sheet number)

library(aj412s)
df <- openxlsx(파일명.xlsx, header=T, skip=number, sheet=sheet number)

# 또는...
# df<-files22()

df<-data.frame(df) # 데이터 조작 오류 방지를 위해 ...

)---"),

  page("Matrix 만들기",
r"---(matrix는 같은 속성의 값을 행과 열로 배열한 자료입니다.
byrow=T이면 값을 행 방향으로 채웁니다. x[행, 열]로 원소를 선택합니다.)---",
r"---(x<-matrix(1:9, nrow=3, byrow=T)
x
x[1,3]

Mpower(x, 1)
Mpower(x, 3)
)---"),

  page("List 만들기",
r"---(list는 벡터, data.frame 등 서로 다른 형태의 자료를 하나로 묶습니다.
[[번호]]로 원소를 꺼내고, 꺼낸 원소가 data.frame이면 $변수명으로 접근합니다.)---",
r"---(x<-rep(1:3, 3)
df<-data.frame(
   id=c(1,2,3,4),
   gender=c('1','1','2','2'),
   income=c(2000, 2300, 4500, 4000)  )

datalist<-list(x, df)

datalist[[1]]

datalist[[2]]$income)---"),

  page("Data솎아내기/변수에 설명(label) 추가",
r"---(행열에서 필요없는 행과 열을 삭제
Hmisc 패키지의 label()로 변수에 설명을 붙일 수 있습니다.
df[행조건, 열번호] 형식으로 원하는 행과 열만 골라냅니다.
열번호 앞의 마이너스(-)는 해당 변수를 삭제한다는 뜻입니다.)---",
r"---(library(aj412s)
library(dplyr)

# row(행)의 삭제
df2<-df[ -c(1,3),  ]  # 첫 번째, 세 번째 열을 삭제
df2<-df[ -c(1:5),  ]  # 첫 번째~다섯 번째 열을 삭제

# 또는... 
df2<-delrow22(df, c(1,3))
df2<-delrow22(df, c(1:5))

# column(열)의 삭제
df2<-df[ , -c(1,3) ]  # 첫 번째, 세 번째 변수를 삭제
df2<-df[ , -c(1:5) ]  # 첫 번째~다섯 번째 행을 삭제

# 또는... delcol22를 사용하면 삭제할 변수명을 적는다
df2<-delcol22(df, 변수명1, 변수명2, 변수명3 ...)

df2<-df[df$gender=='남', ]
또는, df2 <- df %>% filter(gender!='남')

df2<-df[df$gender=='남', c(2, 3)]
df2<-df[df$id>=3, c(2, 3)]
또는, df2 <- df %>% filter(id>=3) %>% select(변수명2, 변수명3)

library(Hmisc)
df<-BasicData
label(df$id) <- '피조사자 ID'
label(df$gender) <- '성별'
label(df$income) <- '소득' )---"),

  page("table로 막대그래프, 행/열의 합과 평균",
r"---(table()은 범주별 빈도수를 계산하며, 그 결과를 barplot()에 넣어 막대그래프를 그립니다.
beside=T는 막대를 옆으로 나란히, horiz=F는 세로 막대로 그립니다.
rowSums/rowMeans는 행별, colSums/colMeans는 열별 합계와 평균입니다.)---",
r"---(table(df$gender, df$day)
barplot(table(df$gender, df$day), beside=T, horiz=F, ylab='빈도수')

tmp<-table(df$gender, df$day)
mktable(tmp)  # 테이블을 엑셀로 저장

# 가로방향으로 비율 계산
prop.table(tmp, margin=2)

# 가로방향으로 비율 계산
round(prop.table(tmp, margin=2), digit=2) 

# rowSums/colSums 예제 데이터
df<-matrix(1:9, 3)
df<-data.frame(df)

rowSums( df[ ,c(1:3) ])
rowMeans(df[ ,c(1:3) ])
colSums( df[ ,c(1:3) ])
colMeans(df[ ,c(1:3) ]) )---"),

  page("ggplot2 산포도와 추세선",
r"---(ggplot()에 데이터와 x, y축 변수를 지정하고 + 기호로 그래프 요소를 더합니다.
geom_point()는 점을, geom_smooth()는 추세선을 그립니다.
method는 lm(직선) 또는 'loess'(곡선)를 지정합니다.
mytheme는 미리 만들어 둔 사용자 theme입니다.)---",
r"---(library(ggplot2); library(aj412s)

mytheme<-theme(
  plot.background = element_rect(fill = 'white', color = 'white', linewidth = 1), # 전체 플롯배경: '#843E3D1C'
  panel.background = element_rect(fill = 'white', color = 'gray'), # 그래프 영역 배경 색
  panel.grid.major = element_line(color = '#0300031C', linewidth = 0.5), # 주요 그리드 선
  panel.grid.minor = element_line(color = 'gray', linewidth = 0.25, linetype = 'dashed'), # 보조 그리드 선
  panel.grid = element_line(color = 'gray', linewidth = 0.5), # 전체 그리드 선 색과 두께
  axis.title.x = element_text(size = 20, color = 'black', hjust=0.5), # X축 제목 스타일
  axis.title.y = element_text(size = 20, color = 'black', hjust=0.5), # Y축 제목 스타일
  axis.text.x = element_text(size = 13, color = 'black', hjust=0.5), # X축 눈금 스타일
  axis.text.y = element_text(size = 13, color = 'black', hjust=0.5), # Y축 눈금 스타일
  plot.title = element_text(size = 20, color = 'black', hjust = 0, vjust = 2, face = 'bold'), # Title 조정
  plot.margin = margin(t = 40, r = 40, b = 40, l = 40), # 플롯 여백
  legend.text = element_text(size = 10),
  legend.title = element_text(size = 10),
  legend.position = 'right'  ## legend.position = 'none' OR 'bottom'
)


df<-icecream
p <- ggplot(df, aes(온도, 판매량) ) +
     geom_point(color='purple', size=4, alpha=0.7) +
     geom_smooth(method = lm, color='blue', lwd=0.8, se=FALSE) +
     mytheme  # geom_smooth의 method='loess'
print(p))---"),

  page("NA 미싱데이터 자료수 확인",
r"---(is.na()는 값이 NA이면 TRUE를 반환하므로, sum()으로 합하면 미싱데이터의 갯수가 됩니다.
na_col()은 데이터셋의 변수별 미싱데이터를 한꺼번에 확인합니다.)---",
r"---(# 방법1: 변수 하나
sum(is.na(df$age))

# 방법2: 데이터셋 전체
# desc33은 전체 변수를 모두 numeric으로 변경해서 기술통계를 구함
# desc33결과 중 NAs는 변수별 미싱데이터 갯수를 리포팅함
library(aj412s)
desc33(df))---"),

  page("변수의 속성 확인",
r"---(class_col()은 데이터셋의 모든 변수가 numeric, character, factor 중
어떤 속성인지 한꺼번에 보여줍니다.)---",
r"---(library(aj412s)
class_col(df))---"),

  page("변수명 변경: colnames()",
r"---(colnames()에 새 이름을 지정해 변수명을 바꿉니다.
전체를 바꿀 때는 변수 수만큼 이름을 지정하고,
하나만 바꿀 때는 [번호]로 위치를 지정합니다.)---",
r"---(df<-data.frame(
     V1=c(1,2,3,1,2,3),
     V2=c(23,45,32,NA,56,76),
     V3=c(1,NA,1,1,2,1)
     )

colnames(df)<-c('index', 'age', 'gender')   # 전체 변경
colnames(df)[3]<-c('성별')                  # 세 번째 변수만 변경

# 변수가 6개인 데이터셋의 경우
colnames(df)<-c('id','brand','conv','satprice','age','gender')
colnames(df)[6]<-c('성별')

# 또는 renaming - 변경할 변수명 입력; 변경 없으면 엔터 입력
library(aj412s)
df2<-renaming(df)

)---"),

  page("index 변수 만들기",
r"---(mkindex()는 데이터셋에 일련번호(index) 변수를 만들어 줍니다.
자료를 정렬하거나 병합할 때 관측치를 구분하는 데 사용합니다.)---",
r"---(library(aj412s)
df <- mkindex(df))---"),

  page("NA 미싱데이터 삭제: complete.cases()",
r"---(complete.cases()는 NA가 없는 행을 TRUE로 표시합니다.
데이터셋 전체를 기준으로 하거나, 특정 변수만 기준으로 삭제할 수 있습니다.
comp22()를 사용하면 같은 작업을 간단히 할 수 있습니다.)---",
r"---(df<-df[complete.cases(df), ]
df<-df[complete.cases(df$conv, df$satprice), ]

# 또는...
df<-comp22(df)
df<-comp22(df, conv, satprice))---"),

  page("변수를 선택해 새 데이터셋 만들기",
r"---(필요한 변수만 골라 새 데이터셋을 만듭니다. 지정한 순서대로 변수가 배열됩니다.
열번호, dplyr의 select(), sel22() 중 편한 방법을 사용합니다.)---",
r"---(df2 <- df[ , c(2, 3, 4:6)]                    # 변수 순서를 지정해 선택
df2 <- df %>% select(brand, year, month:age)  # 변수 순서를 지정해 선택

# 또는...
df2 <- sel22(df, id, dept, brand, age )

# 또는...
index <- c(1, 2, 3, 9)
df2 <- df[ , index])---"),

  page("변수의 속성을 한꺼번에 변경",
r"---(lapply()는 선택한 여러 변수에 같은 함수를 차례로 적용합니다.
결과를 df[, index]에 다시 넣으면 원래 데이터셋의 속성이 바뀝니다.)---",
r"---(index <- c(7, 8, 9, 11)
df[, index] <- lapply(df[, index], as.numeric))---"),

  page("Grouping 변수 만들기",
r"---(연속형 변수를 구간으로 나누어 그룹 변수를 만듭니다.
quantile()로 25%, 50%, 75% 경계값을 구하고, mkgroup()에 지정하면
g_변수명(여기서는 g_expend) 변수가 생성됩니다.)---",
r"---(cn<-quantile(df$expend, c(.25, .5, .75) , na.rm=T)
df<-mkgroup(df, expend, cn))---"),

  page("subset 옵션을 사용한 회귀분석",
r"---(lm()의 subset 옵션에 조건을 지정하면 해당하는 레코드만 사용해 회귀분석합니다.
데이터셋을 따로 만들지 않아도 됩니다.)---",
r"---(library(aj412s)
df<-BasicData

# 연도가 2021이고 dept가 1 또는 2인 레코드
결과 <- lm(expend ~ inc + debt, data=df, subset=(year==2021 & (dept==1 | dept==2)))

# 연도가 2020 또는 2021인 레코드
결과 <- lm(expend ~ inc + debt, data=df, subset=(year==2020 | year==2021))
summary(결과))---"),

  page("dplyr: recode()",
r"---(recode()는 변수의 이전 값을 새 값으로 바꿉니다.
recode()를 사용할 때에는 변수를 '%>%'로 연결하지 않고 df$변수명으로 지정합니다.)---",
r"---(df$brand_se <- recode(df$brand, 'old값1' = 'new값1', 'old값2' = 'new값2')

# 숫자를 재코딩할 경우. recode_values는 dplyr버전이 1.2 이상에서만 탑재되어있음
df$연령대 <- recode_values(df$연령대, 1~4, 2~3, 3~2, 4~1, 5~NA)

# 또는,
library(aj412s)
df$연령대<-recoding(df, 연령대) # 입력값이 없으면 NA로, 새 값을 입력하면 새 값으로 변경

# blank셀은 NA로 채워줌
df[df==''] <- NA

)---"),

  page("문자열: nchar(), substring()",
r"---(문자열 처리를 연습할 data.frame을 만듭니다.
nchar()는 글자의 갯수를 세고, substring(문자열, 시작위치)은 시작위치부터 끝까지의 글자를 솎아냅니다.
(n-1):n을 지정하면 마지막 두 글자와 마지막 한 글자가 각각 출력됩니다.)---",
r"---(v1<-c(101, 102, 103)
v2<-c('경기도 일산구', '경기도 수지구', '경기도 성남시')
df<-data.frame(v1, v2)

head(df)
#    v1            v2
# 1 101 경기도 일산구
# 2 102 경기도 수지구
# 3 103 경기도 성남시

for(i in 1:3) {
  n<-nchar(df$v2[i])                    # 글자의 갯수
  print(substring(df$v2[i], (n-1):n))   # 마지막 글자와 이전 글자 솎아내기
})---"),

  page("문자열: gsub(), paste()",
r"---(gsub('찾을 문자', '바꿀 문자', 대상)는 문자열을 치환합니다.
paste()는 여러 값을 연결해 하나의 문자열로 만듭니다. sep=''이면 빈칸 없이 연결합니다.
앞 페이지에서 만든 df를 사용합니다.)---",
r"---(# gsub - 경기도를 GG로 치환
Ex2<-gsub('경기도', 'GG', df$v2)
print(Ex2)

# paste - 2개 변수를 연속으로 결합해 names변수 만들기
df$names<-paste(df$v1, df$v2, sep='')
df)---"),

  page("dplyr: mutate()",
r"---(mutate()는 기존 변수를 이용해 새 변수를 만듭니다.
평균을 빼면 평균중심화(mean centering) 변수가 되고,
paste()는 여러 변수의 값을 하나의 문자열로 결합합니다.
BasicData는 aj412s 패키지 내장 데이터입니다.)---",
r"---(library(aj412s); library(dplyr)
df <- BasicData %>% mutate(gm.satprice = satprice-mean(satprice, na.rm=T),
                           새변수 = paste(brand, year, sep = '_' ),
                           gm.conv = conv-mean(conv, na.rm=T)))---"),

  page("dplyr: group_by()와 summarize()",
r"---(group_by()로 그룹을 지정하고 summarize()로 그룹별 통계량을 계산합니다.
n()은 그룹별 자료수입니다.
'%>%'는 반드시 앞 줄의 끝에 써야 다음 줄로 이어집니다.)---",
r"---(df %>% group_by(브랜드) %>%
  summarize(편의성평균=mean(편의성, na.rm=T), 표준편차=sd(편의성, na.rm=T), 자료수=n()))---"),

  page("dplyr: select()와 filter()",
r"---(select()는 변수(열)를 선택하고, filter()는 조건에 맞는 관측치(행)를 선택합니다.
조건에서 & 는 '그리고', | 는 '또는'이며, grepl()은 특정 문자를 포함하는지 검사합니다.)---",
r"---(df %>% select(브랜드, 편의성)

df %>% filter(변수E==2015 & 변수M!=2015 | (변수F=='C' | 변수F=='G') )
df %>% filter( grepl('상현동', 시군구) & grepl('상떼빌', 단지명)))---"),

  page("subset()으로 자료 솎아내기",
r"---(subset(데이터셋, 조건, select=변수)은 조건에 맞는 행과 지정한 변수만 솎아냅니다.
 |  는 '또는', & 는 '그리고'입니다.
grepl('K', brand)는 brand의 값에 K가 포함된 레코드를 찾습니다.)---",
r"---(library(aj412s)

# debt 변수값이 29 이상인 것만
subset( BasicData, debt>=29 )

# brand의 값이 KIA 또는 GM인 데이터만
subset( BasicData, (brand=='KIA' | brand=='GM') )

# 1번 변수부터 4번 변수만
subset( BasicData, select=c(1,2,3,4) )

# brand에 K가 포함된 모든 레코드의 1~4번 변수
subset( BasicData, grepl('K', brand), select=c(1,2,3,4) ))---"),


  page("dplyr: arrange(), rename(), relocate()",
r"---(arrange()는 자료를 정렬하며 desc()를 쓰면 내림차순이 됩니다.
rename()은 '새이름=이전이름' 형식으로 변수명을 바꿉니다.
relocate()는 변수의 위치를 옮깁니다.)---",
r"---(df %>% arrange(연령대, 성별)          # 오름차순
df %>% arrange(desc(연령대), 성별)    # 연령대는 내림차순

df <- rename(df, 새변수명1=old변수명1, 새변수명2=old변수명2)
# 또는...
colnames(df)[1]<-c('새변수명')

df <- df %>% relocate(자산, .before = 소득))---"),

  page("데이터 병합: merge()",
r"---(merge()는 두 데이터셋을 공통 변수(by)를 기준으로 합칩니다.
all=T이면 한쪽에만 있는 관측치도 남기고, 없는 값은 NA가 됩니다.
select(data2, -c(v3))처럼 불필요한 변수를 뺀 뒤 병합할 수 있습니다.)---",
r"---(df <- merge(data1, data2, by='id') %>%
      merge(data3, by='id')

df <- merge(data1, select(data2, -c(v3) ) , by='id') %>%
      merge(data3, by='index', all=T))---"),

  page("더미변수 만들기: 방법1 (for 문)",
r"---(더미변수는 범주에 해당하면 1, 아니면 0인 변수입니다.
conv의 값 1~5마다 더미변수를 만들고, for 문과 if 문으로 값을 지정합니다.
NA는 next로 건너뜁니다.)---",
r"---(library(aj412s)
df<-BasicData

unique(df$conv)
# conv의 변수값: 3 NA  2  1  4  5

df$dum1<-0; df$dum2<-0; df$dum3<-0; df$dum4<-0; df$dum5<-0
n<-nrow(df)

for(i in 1:n) {
    if( is.na(df$conv[i]) ) { next }
    else if( df$conv[i] == 1 ) {df$dum1[i]<-1}
    else if( df$conv[i] == 2 ) {df$dum2[i]<-1}
    else if( df$conv[i] == 3 ) {df$dum3[i]<-1}
    else if( df$conv[i] == 4 ) {df$dum4[i]<-1}
    else if( df$conv[i] == 5 ) {df$dum5[i]<-1}
 })---"),

  page("더미변수 만들기: 방법2 (mkdum)",
r"---(mkdum()을 사용하면 for 문 없이 한 줄로 더미변수를 만들 수 있습니다.
먼저 comp22()로 NA가 있는 자료를 삭제합니다.)---",
r"---(library(aj412s)
df<-BasicData
df<-comp22(df)
df<-mkdum(df, conv))---"),

  page("팩터(factor)",
r"---(범주형 변수는 factor로 지정합니다.
levels에는 원래 값, labels에는 각 값에 붙일 이름을 지정합니다.)---",
r"---(df<-data.frame(
   id=c(1,2,3,4),
   gender=c('1','1','2','2'),
   income=c(2000, 2300, 4500, 4000)  )

df$gender2<-factor(df$gender, levels=c(1, 2), labels=c('남', '여')))---"),

  page("0을 팩터로 지정할 때 주의점",
r"---(숫자를 factor로 바꾼 뒤 다시 as.numeric()을 적용하면
원래 값이 아니라 범주의 순번이 나옵니다. 따라서 0은 1이 됩니다.
원래 값을 되찾으려면 as.numeric(as.character(y))를 사용합니다.)---",
r"---(x<-c(0,1,2)
y<-as.factor(x)
as.numeric(y)
# [1] 1 2 3

as.numeric(as.character(y))
# [1] 0 1 2)---"),

  page("다항로짓(Multinomial Logit)의 base 지정",
r"---(base(기준 범주)를 지정하려면 종속변수를 먼저 factor로 바꿉니다.
relevel()의 ref에 기준이 될 범주를 지정합니다.
여기서는 부채가 collateral인 경우가 기준 범주입니다.)---",
r"---(df$debt3<-as.factor(df$debt3)
df$debt3 <- relevel(df$debt3, ref = 'collateral'))---"),

  page("csv 파일 로딩",
r"---(csv 파일을 읽습니다. 한글 변수명이 있어 글자가 깨지면
fileEncoding과 encoding을 지정합니다.)---",
r"---(library(aj412s)
df<-opencsv(df55.csv)
df<-read.csv('df55.csv')

# 한글 변수명이 있을 경우
df<-opencsv(df55.csv)
df<-read.csv('df55.csv', fileEncoding='CP949', encoding='UTF-8'))---"),

  page("csv 파일 저장",
r"---(write.csv() 또는 mkcsv()로 데이터셋을 csv 파일로 저장합니다.
QGIS에서 불러올 파일은 fileEncoding='EUC-KR'로 저장합니다.)---",
r"---(write.csv(df, 'ABC.csv')
write.csv(df, 'ABC.csv', fileEncoding='EUC-KR' ) # Qgis로 불러오는 csv파일 만들기

# 또는...
mkcsv(df, 'data.csv'))---"),

  page("Excel 파일 로딩과 저장",
r"---(openxlsx() 또는 readxl 패키지의 read_xlsx()로 엑셀 파일을 읽고,
writexl 패키지의 write_xlsx() 또는 mkxlsx()로 저장합니다.)---",
r"---(# 로딩
df<-openxlsx(df88.xlsx)
# 또는...
library(readxl)
df<-read_xlsx('df88.xlsx')

# 저장
library(writexl)
write_xlsx(df, '파일명.xlsx')
# 또는...
mkxlsx(df, 파일명.xlsx))---"),

  page("TXT 파일 로딩",
r"---(read.table()은 구분자가 있는 텍스트 파일을 읽습니다.
sep에 구분자를 지정하고, 한글이 있으면 fileEncoding을 지정합니다.)---",
r"---(df <- read.table('젠트리지수.txt',
          header = TRUE,             # 첫 행이 변수명인 경우 TRUE
          sep = '|',                 # 구분자를 | 로 지정
          stringsAsFactors = FALSE,
          fileEncoding = 'UTF-8')    # 한글 인코딩 문제 방지)---"),

  page("tidyr I (CASE1): long/wide format",
r"---(wide format은 항목이 여러 열에 펼쳐진 형태이고,
long format은 항목명과 값이 두 열에 쌓인 형태입니다.
pivot_longer()는 wide를 long으로, pivot_wider()는 long을 wide로 바꿉니다.)---",
r"---(# Example DATA
df<-matrix(1:15, nrow=3, byrow=T)
df<-data.frame(df)
colnames(df)<-c('구분ID', 'Q1', 'Q2', 'Q3', 'Q4')
df[1,1]<-'A1'; df[2,1]<-'A2'; df[3,1]<-'A3'
df

# long format으로 변경
library(tidyverse)
df_long <- df %>% pivot_longer(cols=2:5)
colnames(df_long)<-c('구분ID', 'Quarter', 'Value')
df_long

# wide format으로 변경
df_wide <- df_long %>% pivot_wider(
    names_from = Quarter,     # 어떤 열을 새 열로 만들 것인지
    values_from = Value       # 어떤 값을 채워 넣을 것인지
  )
df_wide)---"),

  page("tidyr I (CASE2): 열 이름으로 선택",
r"---(ends_with('score')처럼 열 이름의 규칙으로 변환할 열을 선택할 수 있습니다.
names_to는 열 이름이 들어갈 새 변수, values_to는 값이 들어갈 새 변수입니다.)---",
r"---(library(tidyr); library(dplyr)
df <- tibble(
  id = c(1:3),
  math_score = c(90, 85, 88),
  english_score = c(80, 78, 92)
  )

df_long <- df %>%
  pivot_longer(
    cols = ends_with('score'),   # 변환할 열 선택
    names_to = 'subject',        # 새 변수 이름 (열 이름이 값으로 감)
    values_to = 'score'          # 새 변수 값
  )

df_wide <- df_long %>%
  pivot_wider(
    names_from = subject,     # 어떤 열을 새 열로 만들 것인지
    values_from = score       # 어떤 값을 채워 넣을 것인지
  ))---"),

  page("tidyr II: 새 변수 결합과 선택",
r"---(paste()로 두 변수를 결합해 새 변수를 만든 뒤,
select()로 필요한 변수를 원하는 순서로 선택합니다.)---",
r"---(library(tidyr); library(dplyr)
data1 <- data %>% mutate(새변수 = paste(V1, V2, sep = '_' ) )
data2 <- data1 %>% select(새변수, V1, V2, V3, V4))---"),

  page("wide/long 예제: 가상 데이터 만들기",
r"---(지역(id)별 용도지역(type)의 면적(area) 데이터를 만듭니다.
cbind()로 묶으면 모든 값이 문자가 되므로 area는 as.numeric()으로 숫자로 바꿉니다.
sel22()로 필요한 변수만 솎아냅니다.)---",
r"---(library(aj412s); library(dplyr); library(tidyr)

id<-c('수원시', '수원시', '수원시', '수원시', '용인시', '용인시', '성남시', '성남시', '성남시')
useless<-c(11, 22, 33, 44, 55, 66, 77, 88, 99)
type<-c('주거', '상업', '공업', '녹지', '주거', '공업', '상업', '공업', '녹지')
area<-c(11, 12, 14, 15, 23, 25, 34, 35, 39)
df<-data.frame(cbind(id, type, area, useless))
df$area<-as.numeric(df$area)     # area의 데이터를 숫자로 지정

df2<-df%>%select(id, type, area)
또는, df2<-sel22(df, id, type, area)    # df에서 id, type, area만 솎아내기)---"),

  page("wide/long CASE 1: wide format",
r"---(pivot_wider()로 type의 값(주거, 상업, 공업, 녹지)을 각각의 열로 펼칩니다.
id_cols는 행을 구분하는 변수입니다. 해당 값이 없는 칸은 NA가 되므로 0으로 바꿉니다.
mkcsv()로 결과를 csv파일로 저장합니다.)---",
r"---(df_wide <- df %>%
  pivot_wider(
    id_cols = id,
    names_from = type,
    values_from = area
  )

df_wide[is.na(df_wide)]<-0
df_wide

mkcsv(df_wide, 'df_wide면적.csv'))---"),

  page("wide/long CASE 2: long format",
r"---(pivot_longer()로 여러 열을 다시 type과 area 두 열로 쌓습니다.
cols에는 변환할 열 이름을 지정합니다.)---",
r"---(df_long <- df_wide %>%
  pivot_longer(
    cols = c('주거', '상업', '공업', '녹지'),
    names_to = 'type',
    values_to = 'area'
  )

df_long[is.na(df_long)]<-0
df_long

mkcsv(df_long, 'df_long면적.csv'))---"),

  page("wide/long CASE 3, 4: 합계와 평균",
r"---(group_by()로 지역(id)을 지정하고 summarize()로 면적의 합계와 평균을 계산합니다.)---",
r"---(# CASE 3: 면적합계
df_면적합계<- df %>% group_by(id) %>% summarize(면적합계=sum(area, na.rm=T))
df_면적합계
mkcsv(df_면적합계, 'df_sum면적.csv')

# CASE 4: 면적평균
df_면적평균<- df %>% group_by(id) %>% summarize(면적평균=mean(area, na.rm=T))
df_면적평균
mkcsv(df_면적평균, 'df_mean면적.csv'))---"),

  page("wide/long NOTE: 두 데이터셋 병합",
r"---(앞에서 만든 두 결과처럼 공통 변수(id)가 있는 데이터셋은 merge()로 합칩니다.
all=T이면 한쪽에만 있는 id도 남깁니다.)---",
r"---(df1<-df_면적합계
df2<-df_면적평균
df3 <- merge(df1, df2, by='id', all=T)
df3)---"),

  page("KOSIS: API key 준비",
r"---(KOSIS(국가통계포털)의 Open API로 통계자료를 직접 내려받을 수 있습니다.
API key는 https://kosis.kr/openapi/ 에서 발급받습니다.
자료의 Code Book은 https://kosis.kr/openapi/devGuide/devGuide_0101List.do 에 있습니다.
발급받은 key는 개인 정보이므로 공개 저장소에 올리지 않도록 주의하세요.)---",
r"---(library(kosis)

kosis.setKey(apiKey='당신의 API값을 입력하세요'))---"),

  page("KOSIS: 통계자료 내려받기",
r"---(getStatData()에 조회할 통계표를 지정합니다.
  orgId : 조직 ID,  tblId : 통계표 ID,  itmId : 항목 ID
  prdSe : 수록주기 D(일), M(월), Q(분기), H(반기), Y(년)
  newEstPrdCnt : 최근 몇 개 시점을 받을지 (숫자, 따옴표 없음)
  startPrdDe, endPrdDe : 시작과 끝 시점,  objL1~objL3 : 분류 ID
'숫자' 자리와 빈 따옴표에는 원하는 값을 입력하세요.)---",
r"---(kosis데이터 <- getStatData(
  orgId = '',
  tblId = '',
  prdSe = '',
  itmId = '',
  newEstPrdCnt = 숫자,
  startPrdDe='',
  endPrdDe='',
  objL1='',
  objL2='',
  objL3=''
))---"),

  page("KOSIS: Data Format의 변경",
r"---(내려받은 자료는 지역(V1), 항목(V2), 연도(V3), 값(V4)이 쌓인 long format인 경우가 많습니다.
pivot_wider()로 항목(V2)을 각각의 열로 펼친 뒤 csv파일로 저장합니다.
주석 처리한 두 줄은 지역과 항목을 하나의 분류 변수로 결합하는 방법입니다.)---",
r"---(data=data.frame(
  V1=c('서울', '서울', '서울','서울', '서울', '서울', '경기도', '경기도', '경기도','경기도', '경기도', '경기도'),
  V2=c('노동','노동','노동', '광업','광업','광업','노동','노동','노동', '광업','광업','광업' ),
  V3=c(2023, 2022, 2021, 2023, 2022, 2021, 2023, 2022, 2021,2023, 2022, 2021),
  V4=c(4433, 4444, 4455, 4466, 4488, 4499, 8833, 8844, 8855, 8866, 8888, 8899)
)

library(tidyr); library(dplyr)
# data91 <- data %>% mutate(분류 = paste(V1, V2, sep = '_' ) )
# data92 <- data91 %>% select(분류, V1, V3, V4)

# wide format으로 변환
data2 <- data %>% pivot_wider(
  names_from = V2,
  values_from = V4
  )
data2

write.csv(data2, 'data2.csv', fileEncoding='EUC-KR' ))---"),

  page("git, devtools, usethis 명령문",
r"---(git 명령문은 R 콘솔이 아닌 터미널에서 실행합니다.
add(변경 파일 선택) → commit(기록) → push(GitHub에 올리기) 순서입니다.
usethis::use_data()는 데이터셋을 패키지의 data 폴더에 저장합니다.)---",
r"---(# 터미널에서 실행
# git add .
# git commit -m "first commit"
# git push origin main      # 또는 master

# R 콘솔에서 실행
remotes::install_github('ssbaj/aj412s')
usethis::use_data(데이터셋))---")
  )

  # ---- 팝업창 ---------------------------------------------------------------
  if (!requireNamespace("tcltk", quietly = TRUE)) stop("tcltk 패키지를 사용할 수 없습니다.")
  library(tcltk)

  n <- length(pages)
  titles <- paste0(seq_len(n), ". ", vapply(pages, function(p) p$title, character(1)))
  texts <- lapply(pages, function(p) trimws(p$code, "left"))   # 수정한 명령문 보관
  current <- 1L

  # 실행 환경: 창을 닫을 때까지 유지 (앞 페이지에서 만든 변수를 다음 페이지에서 사용)
  env <- new.env(parent = globalenv())
  if (requireNamespace("aj412s", quietly = TRUE)) {
    in_pkg <- utils::data(package = "aj412s")$results[, "Item"]
    for (nm in intersect("BasicData", in_pkg))
      utils::data(list = nm, package = "aj412s", envir = env)
  }

  win <- tktoplevel()
  tkwm.title(win, "e_datamining : 데이터마이닝 R 명령문 (Ctrl+Enter 실행)")
  sw <- as.integer(tclvalue(tkwinfo("screenwidth", ".")))
  sh <- as.integer(tclvalue(tkwinfo("screenheight", ".")))
  tkwm.geometry(win, paste0(min(sw - 60L, 1400L), "x", min(sh - 100L, 750L)))

  top <- ttkframe(win, padding = 6)
  body <- ttkframe(win, padding = 6)
  tkpack(top, side = "top", fill = "x")
  tkpack(body, side = "top", fill = "both", expand = TRUE)

  choice <- tclVar(titles[1])
  combo <- ttkcombobox(top, textvariable = choice, state = "readonly", width = 45,
                       height = 25, values = as.tclObj(titles))

  # 왼쪽: 설명(읽기 전용) + 명령문(수정 가능)
  pw <- ttkpanedwindow(body, orient = "horizontal")   # 가운데 선을 끌어 좌/우 폭 조절
  tkpack(pw, fill = "both", expand = TRUE)
  left <- ttkframe(pw)
  explain <- tktext(left, width = 1, height = 7, wrap = "word", font = "Arial 14",
                    padx = 8, pady = 4, background = "#FFF8E1")
  code <- tktext(left, width = 1, height = 1, wrap = "none", font = "Consolas 15",
                 undo = TRUE, autoseparators = TRUE, maxundo = -1)
  ys <- ttkscrollbar(left, orient = "vertical", command = function(...) tkyview(code, ...))
  xs <- ttkscrollbar(left, orient = "horizontal", command = function(...) tkxview(code, ...))
  tkconfigure(code, yscrollcommand = function(...) tkset(ys, ...),
              xscrollcommand = function(...) tkset(xs, ...))
  tkgrid(explain, columnspan = 2, sticky = "ew", pady = c(0, 4))
  tkgrid(code, ys, sticky = "nsew")
  tkgrid(xs, sticky = "ew")
  tkgrid.rowconfigure(left, 1, weight = 1)
  tkgrid.columnconfigure(left, 0, weight = 1)

  # 오른쪽: 실행 결과
  right <- ttkframe(pw)
  out <- tktext(right, width = 1, height = 1, wrap = "none", font = "Consolas 14",
                background = "#FAFAFA", padx = 6)
  oy <- ttkscrollbar(right, orient = "vertical", command = function(...) tkyview(out, ...))
  ox <- ttkscrollbar(right, orient = "horizontal", command = function(...) tkxview(out, ...))
  tkconfigure(out, yscrollcommand = function(...) tkset(oy, ...),
              xscrollcommand = function(...) tkset(ox, ...))
  tkgrid(out, oy, sticky = "nsew")
  tkgrid(ox, sticky = "ew")
  tkgrid.rowconfigure(right, 0, weight = 1)
  tkgrid.columnconfigure(right, 0, weight = 1)
  tktag.configure(out, "cmd", foreground = "#0D47A1")
  tktag.configure(out, "err", foreground = "#C62828")

  tkadd(pw, left, weight = 1)
  tkadd(pw, right, weight = 1)

  editor_text <- function() tclvalue(tkget(code, "1.0", "end-1c"))
  set_editor <- function(text) {
    tkdelete(code, "1.0", "end")
    tkinsert(code, "end", text)
    tcl(code, "edit", "reset")
  }
  set_explain <- function(text) {
    tkconfigure(explain, state = "normal")
    tkdelete(explain, "1.0", "end")
    tkinsert(explain, "end", text)
    tkconfigure(explain, state = "disabled")
  }
  out_add <- function(text, tag = NULL) {
    tkinsert(out, "end", text, tag)
    tksee(out, "end")
  }
  out_clear <- function() tkdelete(out, "1.0", "end")

  # 명령문을 한 식씩 실행해 화면에 출력 (오류가 나도 다음 식을 계속 실행)
  run_text <- function(text) {
    if (!requireNamespace("aj412s", quietly = TRUE))
      text <- gsub("library\\(aj412s\\)(; )?", "", text)
    exprs <- tryCatch(parse(text = text, keep.source = TRUE, encoding = "UTF-8"),
                      error = function(e) { out_add(paste0(conditionMessage(e), "\n"), "err"); NULL })
    if (is.null(exprs)) return(invisible(NULL))
    refs <- attr(exprs, "srcref")
    for (k in seq_along(exprs)) {
      src <- paste(as.character(refs[[k]]), collapse = "\n")
      out_add(paste0("> ", gsub("\n", "\n+ ", src), "\n"), "cmd")
      failed <- FALSE
      res <- utils::capture.output(tryCatch(
        withCallingHandlers({
          v <- withVisible(eval(exprs[[k]], env))
          if (v$visible) print(v$value)
        },
        warning = function(w) { cat("경고:", conditionMessage(w), "\n"); invokeRestart("muffleWarning") },
        message = function(m) { cat(conditionMessage(m)); invokeRestart("muffleMessage") }),
        error = function(e) { failed <<- TRUE; cat("오류:", conditionMessage(e), "\n") }))
      if (length(res)) out_add(paste0(paste(res, collapse = "\n"), "\n"), if (failed) "err")
    }
    invisible(NULL)
  }

  # Ctrl+Enter: 블럭 지정이 있으면 그 부분만, 없으면 커서가 있는 줄의 명령문만 실행
  run <- function() {
    texts[[current]] <<- editor_text()
    r <- as.character(tcl(code, "tag", "ranges", "sel"))
    if (length(r) >= 2) {
      text <- tclvalue(tkget(code, r[1], r[2]))          # 블럭 지정: 그 부분만
    } else {                                              # 지정 없음: 커서가 있는 줄의 명령문만
      ln <- as.integer(strsplit(tclvalue(tkindex(code, "insert")), ".", fixed = TRUE)[[1]][1])
      text <- tclvalue(tkget(code, paste0(ln, ".0"), paste0(ln, ".end")))
      ex <- tryCatch(parse(text = texts[[current]], keep.source = TRUE, encoding = "UTF-8"),
                     error = function(e) NULL)
      for (rf in attr(ex, "srcref"))   # 여러 줄에 걸친 명령문이면 그 명령문 전체
        if (rf[1] <= ln && ln <= rf[3]) { text <- paste(as.character(rf), collapse = "\n"); break }
    }
    tkconfigure(win, cursor = "watch")
    tcl("update", "idletasks")
    on.exit(tkconfigure(win, cursor = ""))
    run_text(text)
    out_add("\n")
  }

  started <- FALSE
  show <- function(i) {
    i <- min(n, max(1L, as.integer(i)))
    if (started) texts[[current]] <<- editor_text()   # 첫 호출 땐 편집창이 비어 있어 저장하면 1번 명령문이 지워짐
    started <<- TRUE
    current <<- i
    tclvalue(choice) <- titles[i]
    set_explain(pages[[i]]$explain)
    set_editor(texts[[i]])
    out_clear()
    tkconfigure(counter, text = paste(i, "/", n))
    tkfocus(code)
  }
  step <- function(by) show(current + by)
  restore <- function() { set_editor(trimws(pages[[current]]$code, "left")) }
  copy <- function() { tkclipboard.clear(); tkclipboard.append(editor_text()) }

  counter <- ttklabel(top, text = "")
  tkpack(ttkbutton(top, text = "◀ 이전", command = function() step(-1L)), side = "left", padx = 3)
  tkpack(combo, side = "left", padx = 3)
  tkpack(ttkbutton(top, text = "다음 ▶", command = function() step(1L)), side = "left", padx = 3)
  tkpack(ttkbutton(top, text = "원래대로", command = restore), side = "left", padx = 3)
  tkpack(ttkbutton(top, text = "명령문 복사", command = copy), side = "left", padx = 3)
  tkpack(tkbutton(top, text = "▶ RUN (Ctrl+Enter)", command = function() run(), bg = "#2E7D32",
                  fg = "white", activebackground = "#43A047", activeforeground = "white",
                  font = "Arial 13 bold", padx = 12), side = "left", padx = 12)
  tkpack(ttkbutton(top, text = "결과 지우기", command = out_clear), side = "left", padx = 3)
  tkpack(ttkbutton(top, text = "닫기", command = function() tkdestroy(win)), side = "right", padx = 3)
  tkpack(counter, side = "right", padx = 6)

  tkbind(combo, "<<ComboboxSelected>>", function() show(match(tclvalue(choice), titles)))
  tkbind(win, "<Alt-Right>", function() step(1L))
  tkbind(win, "<Alt-Left>", function() step(-1L))
  tkbind(win, "<F5>", function() run())
  # Ctrl+Enter: 실행 (break로 편집창에 줄바꿈이 들어가지 않게 함)
  run_key <- function() run()
  tcl("bind", code, "<Control-Return>", paste(.Tcl.callback(run_key), "; break"))

  show(1L)
  tkraise(win)
  tkfocus(code)
  invisible(list(window = win, show = show, run = run, env = env, pages = titles))
}
