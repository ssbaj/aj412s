# aj412s/R/e_graph.R   (aj412s 패키지 소스 폴더의 R 폴더에 넣습니다)
# 사용법:
#   library(aj412s)
#   e_graph()          # RStudio 콘솔에 입력하면 팝업창이 실행됩니다.
#
# 팝업창 왼쪽에는 R 명령문, 오른쪽에는 그 명령문으로 생성한 그래프가 표시됩니다.
# 왼쪽 명령문을 수정한 뒤 "▶ RUN" 버튼(또는 F5, Ctrl+Enter)을 누르면 그래프가 바뀝니다.
# "원래대로" 버튼은 수정한 명령문을 처음 상태로 되돌립니다.
# 예제 데이터는 aj412s 패키지의 data(aj412s/data)에서 읽습니다.

#' e_graph: R 명령문과 그래프를 함께 보여주는 팝업창 실행
#' @export
e_graph <- function() {
  # 설치된 aj412s 패키지 폴더 (그 안의 data 폴더를 보조로 확인)
  home <- system.file(package = "aj412s")
  if (!nzchar(home)) home <- "C:/aj412s"
  data_dir <- file.path(home, "data")      # aj412s/data

  # ---- 화면에 보여주고 실행하는 명령문 ---------------------------------------
  # 각 페이지는 library와 데이터 준비까지 포함하므로 단독으로 실행됩니다.

  # 나만의 theme (mytheme를 사용하는 페이지 앞에 붙임)
  theme_eg <- r"---(# 나만의 theme 만들기 -------------------
library(ggplot2)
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

)---"

  pages <- list(

  # ================ 1. 막대그래프 (기초 -> 응용) ================
"Barplot: stack" = r"---(# Barplot Count : Stacking ------
library(ggplot2); library(car)   # Salaries 데이터
p<-ggplot(Salaries, aes(x=rank, fill=sex)) +
   geom_bar(position='stack') +
   labs(title='position=stack')

q<-ggplot(Salaries, aes(x=rank)) +
   geom_bar(fill='steelblue', stat='count', width=0.5, alpha=0.7) +
   labs(title='Data')

r<-ggplot(Salaries, aes(x=salary, fill=rank)) +
  geom_histogram(bins=30, alpha=0.7, col='black') +
  labs(title='Data', x='Salary', y='Count')

s<-ggplot(Salaries, aes(x=salary, fill=rank)) +
   geom_histogram(bins=30, alpha=0.7) +                       # 막대: 외곽선 없음
   geom_step(aes(x=salary), stat='bin', bins=30, pad=TRUE,    # 전체 윤곽선만 검정
            direction='mid', inherit.aes=FALSE, color='black') +
   labs(title='Descriptive of data', x='Salary', y='Count')
s)---",

"Barplot: dodge" = r"---(# Barplot Count : Side Arrange ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(Salaries, aes(x=rank, fill=sex)) +
  geom_bar(position='dodge') +
  labs(title='position=dodge'))---",

"Barplot: fill (비율)" = r"---(# Barplot Percent ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(Salaries, aes(x=rank, fill=sex)) +
  geom_bar(position='fill') +
  labs(title='position=fill'))---",

"막대그래프: 변수1의 갯수" = paste0(theme_eg, r"---(## 막대그래프: 변수1 / 변수1의 갯수 -------------------
library(aj412s); library(ggplot2); library(dplyr)
df<-BasicData
df<-comp22(df)

# 1. geom_bar()의 stat = 'count'를 사용하면 각 범주의 빈도를 y축 값으로 사용
# 2. stat = 'identity'를 사용하면 x-y값으로 막대그래프 작성
ggplot(data=df, aes(x=conv)) +
  geom_bar(fill='steelblue', stat='count', width=0.5, alpha=0.7) +
  mytheme + labs(x='편의성 정도', y='빈도수'))---"),

"막대그래프: 성별 평균" = paste0(theme_eg, r"---(## 막대그래프: 변수1 / 변수2의 평균 -------------------
# 예제2: stat='identity'
library(aj412s); library(ggplot2); library(dplyr)
df<-BasicData
df<-comp22(df)
tmp1<-df%>%group_by(gender)%>%summarize(평균=mean(conv) )
head(tmp1)
tmp1$gender<-as.factor(tmp1$gender)

mycols(0.1, 0.25, 0.02)
ggplot(data=tmp1, aes(x=gender, y=평균)) +
  geom_bar(fill='#1A4005C6', stat='identity', width=0.3, alpha=.7) +
  mytheme + labs(x='성별', y='평균') + ylim(0, 3))---"),

"막대그래프: 가구원수별 소득평균" = paste0(theme_eg, r"---(## 막대그래프: 변수1 / 변수2의 평균 -------------------
library(aj412s); library(ggplot2); library(dplyr)
Adata<-BasicData
tmp2<-Adata %>% group_by(nfamily) %>% summarize(소득평균=mean(inc))
tmp2

ggplot(data=tmp2, aes(x=nfamily, y=소득평균)) +
  geom_bar(stat='identity', fill='#00BFFFFF', width=0.5, alpha=0.8) +
  mytheme +
  geom_text(aes(label = paste0( round(소득평균, 0), '만') ),
            vjust = 0.0, # 막대 상단에 위치. 중간위치는 10 정도
            color = 'black', size = 5) +
  labs(x='가구원수' , y='소득평균'))---"),

"막대그래프" = r"---(# 막대그래프 with ggplot --------
# X축을 factor로 지정해야만 X값이 지정한 순서대로 출력됨
# 막대그래프 오름차순: ggplot(data=경상수지, aes(x=reorder(year, -경상수지평균), y=경상수지평균)) ... )
# 막대그래프 내림차순: ggplot(data=경상수지, aes(x=reorder(year, 경상수지평균), y=경상수지평균)) ... )
library(ggplot2); library(scales)
xx <- c('30세이하', '30대', '40대', '50대', '60세이상')
yy <- c(90.6, 81.5, 73.2, 69.4, 65)
Adata<-data.frame(xx,yy)
# X축을 factor로 지정해야만 X값이 지정한 순서대로 출력된다
Adata$xx <- factor(Adata$xx,levels=c('30세이하','30대','40대','50대','60세이상'))

ggplot(data=Adata, aes(x=xx, y=yy, fill='steelblue')) +
  theme_bw() +                                           # 셋업
  geom_bar(stat='identity', col='black', width=0.7) +    # 셋업
  theme(axis.text.x=element_text(size= 16 , angle=-40) ) +  # X값
  theme(axis.text.y=element_text(size= 16) ) +           # Y값
  scale_y_continuous(labels =scales:: comma) +           # Y값 자리수
  labs(title='연도별 경상수지', x='연도', y='경상수지') +  # 제목
  theme(title=element_text(size=26 , face='bold')) +     # 제목 크기
  theme(axis.title.x = element_text(size= 20 , face='bold')) +  # X축명크기
  theme(axis.title.y = element_text(size= 20 , face='bold')) +  # Y축명크기
  geom_text(data=Adata, aes(y=yy, label = round(yy, 0) , vjust=-1, size=15) ) +  # 막대숫자
  theme(legend.position = 'none') +                      # 범례삭제
  ylim(0, 100)                                           # Y축범위)---",

"막대그래프: 성별 학점 비율" = paste0(theme_eg, r"---(## 막대그래프: 변수 3개 --------------------
library(ggplot2); library(dplyr)
Adata<-StudyExhaust
tmp3<-table(Adata$gpa, Adata$gender)
tmp3<-as.data.frame(tmp3)
tmp3
colnames(tmp3)<-c('학점', '성별', 'freq')

# 성별에 따른 총 빈도 계산 (비율 계산을 위함)
tmp3_summary <- tmp3 %>%
  group_by(성별) %>%
  mutate(total_freq = sum(freq)) %>%
  ungroup() %>%
  mutate(percentage = freq / total_freq * 100)
tmp3_summary

# 학점과 성별을 팩터로 변환 (ggplot2에서 순서대로 표시되도록)
tmp3_summary$학점 <- factor(tmp3_summary$학점, levels = c(1, 2, 3, 4, 5))
tmp3_summary$성별 <- factor(tmp3_summary$성별, levels = c(0, 1), labels = c('여성', '남성'))
tmp3_summary

green_palette <- c('#D0F0C0', '#A0D090', '#70B060', '#409030', '#107000') # 예시 색상

ggplot(data=tmp3_summary, aes(x = 성별, y = percentage, fill = 학점)) +
  geom_bar(stat = 'identity', position = 'stack', width=0.7) +
  scale_fill_manual( values = green_palette, name = '학점') +
  labs(title = '성별에 따른 학점 비율', x = '성별', y = '비율 (%)' ) + mytheme +
  # 각 막대 위에 비율 텍스트 추가 (선택 사항)
  geom_text(aes(label = paste0(round(percentage, 1), '%')),
            position = position_stack(vjust = 0.5), # 막대 중앙에 위치
            color = 'black', size = 4))---"),

"위로 쌓기 + Freq" = paste0(theme_eg, r"---(## 위로 쌓기 + Freq ---------------
library(ggplot2); library(dplyr)
Adata<-StudyExhaust
tmp3<-table(Adata$gpa, Adata$gender)
tmp3<-as.data.frame(tmp3)
tmp3
colnames(tmp3)<-c('학점', '성별', 'freq')
tmp3$성별 <- factor(tmp3$성별, levels = c(0, 1), labels = c('여성', '남성'))
my_palette <- c('#1A056655', '#1A05661C') # 예시 색상

ggplot(data=tmp3, aes(x=학점, y=freq, fill=성별)) +
  geom_bar(stat='identity', position='stack', col='black') +
  labs(title='Position=stack', x='성별', y='빈도수') + mytheme +
  scale_fill_manual( values = my_palette, name = '성별') +
  geom_text(aes(label = freq),
            position = position_stack(vjust = 0.5), # 막대 중앙에 위치
            color = 'black', size = 5))---"),

"x축과 y축 위치 바꾸기" = paste0(theme_eg, r"---(## 막대그래프의 x축과 y축의 위치 변경하기 -------------
library(ggplot2); library(dplyr)
Adata<-StudyExhaust
tmp3<-table(Adata$gpa, Adata$gender)
tmp3<-as.data.frame(tmp3)
tmp3
colnames(tmp3)<-c('학점', '성별', 'freq')
tmp3$성별 <- factor(tmp3$성별, levels = c(0, 1), labels = c('여성', '남성'))
my_palette <- c('#1A056655', '#1A05661C') # 예시 색상

ggplot(data=tmp3, aes(x=reorder(학점, freq), y=freq, fill=성별)) +
  geom_bar(stat='identity', position='stack', col='black') +
  labs(title='Position=stack', x='성별', y='빈도수') + mytheme +
  scale_fill_manual( values = my_palette, name = '성별') +
  geom_text(aes(label = freq),
            position = position_stack(vjust = 0.5), # 막대 중앙에 위치
            color = 'black', size = 5) + coord_flip())---"),

  # ================ 2. 산포도와 직선 ================
"산포도: scatr" = r"---(# ---- 산포도 with scatr -------------------
library(scatr)
scatr::scat(data=KoreaMacro, x='경상수지', y='kospi'))---",

"산포도: scatr + smooth" = r"---(# ---- 산포도 with scatr -------------------
library(scatr)
df<-as.data.frame(KoreaMacro)
scatr::scat(data=df, x='경상수지', y='kospi', line='smooth', se=TRUE))---",

"산포도: scatr 시간순" = r"---(# ---- 산포도 with scatr -------------------
library(scatr)
df<-as.data.frame(KoreaMacro)
df$index00<-seq_len(nrow(df))   # 관측 순번
scatr::scat(data=df, x='index00', y='경상수지', line='smooth', se=TRUE))---",

"산포도 + 회귀선: mtcars" = r"---(library(ggplot2)
ggplot(data=mtcars, aes(x=wt, y=mpg)) +
  geom_point(pch=17, color='blue', size=2, alpha=0.3) +
  geom_smooth(method='lm', color='red', linetype=2) +
  labs(title='Automobile Data', x='Weight', y='Miles Per Gallon'))---",

"코스피 산포도" = r"---(# -- geom_point산포도 with ggplot -------
library(dplyr); library(aj412s); library(ggplot2); library(ggthemes)
Adata<-KoreaMacro
Adata<-as.data.frame(Adata)

## geom_point의 alpha는 포인트의 투명도를 지정
ggplot(data=Adata, aes(x=yearmonth, y=kospi)) + geom_point(size=3, alpha=0.3, col='steelblue') +
    geom_line(group=1, col='black') +
    labs(x='시간', y='코스피지수', title='코스피지수의 변화',
    subtitle='코스피 인덱스의 시간에 따른 변화 추이 분석',
    caption='Source: Account' ))---",

"수직선과 수평선" = r"---(# Vertical and Horizontal lines ------------
library(ggplot2)
ggplot(mtcars, aes(x=wt, y=mpg)) +
  geom_point() +
  geom_hline(yintercept=20, color='red', linewidth=1, lty='dashed') +
  geom_vline(xintercept=3.5, color='blue', linewidth=1, lty='dotted') +
  theme_bw())---",

"기울기 직선 (abline)" = r"---(# 절편과 기울기로 직선 그리기 ------------
library(ggplot2)
ggplot(mtcars, aes(x=wt, y=mpg)) +
  geom_point() +
  geom_abline(intercept=25, slope = -0.8, col='red', linewidth=1, lty='solid') +
  theme_bw())---",

"Legend 사용" = r"---(# Legend Usage ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(Salaries, aes(x=yrs.since.phd, y=salary, color=rank, shape=sex)) +
  geom_point())---",

"Bubble Chart" = r"---(# Bubble Chart ------
library(ggplot2)
ggplot(mtcars, aes(x=wt, y=mpg, size=disp)) +
  geom_point(shape=21, color='black', fill='cornsilk') +
  labs(x='Weight', y='Miles Per Gallon', title='Bubble Chart', size='Engine\nDisplacement'))---",

"Point and Lines" = r"---(# Point and Lines ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(data=Salaries, aes(x=yrs.since.phd, y=salary,
  linetype=sex, shape=sex, color=sex)) +
  geom_smooth(method=lm, formula=y~poly(x,2), se=FALSE, linewidth=1) +
  geom_point(size=2))---",

  # ================ 3. 선 그래프 ================
"Line Graph: 대출금리" = r"---(# ---- Line Graph 그리기 -------------------
library(ggplot2)
Bdata<-interest
ggplot(data=Bdata, aes(x=index, y=LoanInterest)) + geom_line() + theme_bw())---",

"연도별 코스피평균 직선" = r"---(library(dplyr); library(ggplot2); library(scales)
Adata<-as.data.frame(KoreaMacro)
# -- geom_line직선 with ggplot -------
# -- linetype : blank, solid, dashed, dotted, dotdash, longdash, twodash -------
# KoreaMacro 변수명 재정의
colnames(Adata)<-c('index', 'yearmonth', 'currency', 'cd91', 'bond3yr', 'kospi', 'surplus')

# 직선 그리기를 위한 데이터작업 시작 --------
Adata$year<-as.numeric(substring(Adata$yearmonth, 1,4))
Adata$month<-as.numeric(substring(Adata$yearmonth, 6,7))
코스피<-Adata %>% group_by(year) %>% summarize(KOSPI평균=mean(kospi))
# 직선 그리기를 위한 데이터작업 끝남 --------

p <- ggplot(data=코스피, aes(x=year, y=KOSPI평균)) +
  geom_line(group=1, col='red', linewidth=1) +                      # 직선 셋업
  geom_point(col='red', size=3.0) +                                 # 점 셋업
  geom_text( data=코스피, aes(y=KOSPI평균, label = round(KOSPI평균,0), vjust=-1, size=4) ) +  # y값 표시
  theme(axis.text.x=element_text(color='black', size=13, angle=-40, vjust=-.5)) +  # x축값 표시
  theme(axis.text.y=element_text(color='black', size=13)) +         # y축값 표시
  scale_y_continuous(labels =scales:: comma) +                      # y축값 자리수
  theme(title=element_text(size= 30 , face='bold')) +               # 제목 크기
  theme(axis.title.y = element_text(size= 25 ,face='bold')) +       # y축명크기
  theme(axis.title.x = element_text(size= 25 ,face='bold')) +       # x축명크기
  labs(x='연도', y='연간 코스피평균', title='연도별 코스피평균') +  # xy축/제목 타이틀
  theme(legend.position = 'none')                                   # 범례 삭제
print(p)  # 그래프출력)---",

"line graph의 색깔 지정" = r"---(## line graph의 색깔 지정하기  -----------------
library(aj412s); library(dplyr); library(ggplot2)
df<-line_ggplot_example
df

ggplot(df, aes(x = time, y = prob, color = 직업변화)) +
  geom_line(lwd=2, lty='dashed') + theme_bw() +
  scale_color_manual(values =
                       c( '제조->서비스' = 'blue',
                          '전기->서비스' = 'black',
                          '연구->서비스' = 'red')) +
  theme(title=element_text(size= 20 , face='bold')) +
  # X축명(axis.title.x) 폰트 크기 + X축 숫자 크기(axis.text.x) 및 X축의 기울이기
  theme(axis.title.x = element_text(size= 15 ,face='bold')) +
  theme(axis.text.x=element_text(color='black', size=13, angle=-40, vjust=-.5)) +
  # Y축명(axis.title.y) 폰트 크기 + Y축 숫자 크기(axis.text.y)
  theme(axis.title.y = element_text(size= 15 ,face='bold')) +
  theme(axis.text.y=element_text(color='black', size=13)) +
  labs(x='시간', y='확률', title='시간에 따른 직업변화'))---",

  # ================ 4. 히스토그램과 밀도함수 ================
"히스토그램: ggplot" = r"---(library(ggplot2)
Adata<-interest
ggplot(data=Adata, aes(x=LoanInterest)) + geom_histogram(bins=40))---",

"히스토그램: jmv" = r"---(# 히스토그램 with jmv -------------------
library(jmv)
Adata<-interest
jmv::descriptives(data = interest, vars = LoanInterest, hist=TRUE, dens=TRUE))---",

"jmv histogram: 대출금리" = r"---(# jmv를 이용해 일반신용대출금리를 histogram으로 그리기 ------
library(jmv)
Bdata<-interest
jmv::descriptives(data = Bdata, vars = LoanInterest, hist = T))---",

"density 밀도함수" = r"---(## density 밀도함수 -------------------------
library(ggplot2)
set.seed(22)
df<-data.frame(value=rnorm(1000))   # 예제 데이터
ggplot(df, aes(x = value)) +
  geom_density(fill = 'royalblue', alpha = 0.4, color = 'darkblue') +
  labs(title = 'ggplot2를 이용한 밀도함수', x = '값', y = '밀도') +
  theme_minimal())---",

"밀도함수 3개 겹치기" = r"---(# Overlap-Drawing three density functions ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(data=Salaries, aes(x=salary, fill=rank)) +
  geom_density(alpha=.3))---",

  # ================ 5. 상자그림과 바이올린 ================
"Box plot: singer" = r"---(library(ggplot2); library(lattice)   # singer 데이터
ggplot(singer, aes(x=voice.part, y=height)) + geom_boxplot())---",

"Box plot / Point / Rug" = r"---(# Box plot / Geom Point / Geom Rug ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(Salaries, aes(x=rank, y=salary)) +
  geom_boxplot(fill='cornflowerblue',color='black', notch=TRUE) +
  geom_point(position='jitter', color='blue', alpha=0.5) +
  geom_rug(color='black'))---",

"Violin plot" = r"---(library(ggplot2); library(lattice)   # singer 데이터
ggplot(singer, aes(x=voice.part, y=height)) +
  geom_violin(fill='lightblue') +
  geom_boxplot(fill='lightgreen', width=.2))---",

"Y축 눈금과 X축 라벨" = r"---(# Y-axis Scale and X-axis Label ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(data=Salaries, aes(x=rank, y=salary, fill=sex)) +
  geom_boxplot() +
  scale_x_discrete(breaks=c('AsstProf', 'AssocProf', 'Prof'),
                   labels=c('Assistant_Professor',
                            'Associate_Professor',
                            'Full_Professor')) +
  scale_y_continuous(breaks=c(50000, 100000, 150000, 200000),
                     labels=c('$50K', '$100K', '$150K', '$200K')) +
  labs(title='Faculty Salary by Rank and Sex', x='', y=''))---",

  # ================ 6. 점 그래프 (dotchart) ================
"Dot Chart 1: mtcars" = r"---(# Dot Chart 1 ------
dotchart(mtcars$mpg,
   labels=row.names(mtcars),
   cex=.7,
   main='Gas Mileage for Car Models',
   xlab='Miles Per Gallon'))---",

"Dot Chart 2: cylinder별" = r"---(# Dot Chart 2 ------
x <- mtcars[order(mtcars$mpg),]
x$cyl <- factor(x$cyl)
x$color[x$cyl==4] <- 'red'
x$color[x$cyl==6] <- 'blue'
x$color[x$cyl==8] <- 'darkgreen'
dotchart(x$mpg,
    labels = row.names(x),
    cex=.7,
    groups = x$cyl,
    gcolor = 'black',  # group color
    color = x$color,
    pch=19,
    main = 'Gas Mileage for Car Models_grouped by cylinder',
    xlab = 'Miles Per Gallon'))---",

"dotchart" = r"---(## dotchart 그리기  --------------------
library(aj412s)
Adata<-BasicData
colnames(Adata)
re<-lm(expend~inc+nfamily+gender, data=Adata)

x<-c('소득', '가구원수', '성별')
# ols_pred 또는, lm_pred로 구한 값
y<-c(569, 463, 456)

# 컬러를 구현하기 위한 독립변수와 대응되는 그룹명을 임의로 지정 -------
group<-c('A1', 'A2', 'A3')
dataset<-cbind(x, y, group)
dataset<-as.data.frame(dataset)
dataset$y<-as.numeric(dataset$y)
dataset$group<-as.factor(dataset$group)

dataset$color[dataset$group=='A1']<-'blue'
dataset$color[dataset$group=='A2']<-'red'
dataset$color[dataset$group=='A3']<-'steelblue'

dotchart(dataset$y,
         labels=dataset$x,
         groups=dataset$group,
         gcolor='black',
         color=dataset$color,
         pch=19,
         cex=1.3,
         cex.main=1.5,
         main='독립변수 변화에 따른 소비지출 변화',
         xlab='소비지출'
))---",

"dotchart + 기준선" = r"---(## dotchart 그리기  --------------------
library(aj412s)
Adata<-BasicData
colnames(Adata)
re<-lm(expend~inc+nfamily+gender, data=Adata)

x<-c('소득', '가구원수', '성별')
# ols_pred 또는, lm_pred로 구한 값
y<-c(569, 463, 456)

# 컬러를 구현하기 위한 독립변수와 대응되는 그룹명을 임의로 지정 -------
group<-c('A1', 'A2', 'A3')
dataset<-cbind(x, y, group)
dataset<-as.data.frame(dataset)
dataset$y<-as.numeric(dataset$y)
dataset$group<-as.factor(dataset$group)

dataset$color[dataset$group=='A1']<-'blue'
dataset$color[dataset$group=='A2']<-'red'
dataset$color[dataset$group=='A3']<-'steelblue'

dotchart(dataset$y,
         labels=dataset$x,
         groups=dataset$group,
         gcolor='black',
         color=dataset$color,
         pch=19,
         cex=1.3,
         cex.main=1.5,
         main='독립변수 변화에 따른 소비지출 변화',
         xlab='소비지출'
)

abline(v=464, lty = 'dashed', lwd=2, col = 'blue')
text(x = 464, y = 2, labels = 'Base Line', pos = 4, col = 'blue', srt = 90))---",

  # ================ 7. 원형 그래프 ================
"파이차트1: 대표자 연령 분포" = r"---(## piechart1: 대표자 연령 분포 --------
library(ggplot2); library(aj412s); library(dplyr)
Adata<-BasicData
Adata<-table(Adata$age)
df<-as.data.frame(Adata)
colnames(df)<-c('대표자연령', '빈도수')
df$대표자연령<-as.numeric(df$대표자연령)

# 그래프에 원하는 배열 순서대로  점포명 앞에 A, B, C ...알파벳 포함하기
# 알파벳을 않붙이면 가나다라..순서대로 배열됨
# 그런데, 연령대는 숫자이기 때문에 숫자 순서대로 정렬되므로 알파벳을 않붙여도 됨
class_col(df)
df

df$대표자연령[df$대표자연령==1]<-'20대'
df$대표자연령[df$대표자연령==2]<-'30대'
df$대표자연령[df$대표자연령==3]<-'40대'
df$대표자연령[df$대표자연령==4]<-'50대'

round(df$빈도수/sum(df$빈도수)*100, 0)

## x에 변수명 입력이 없음  -------------
ggplot(df, aes(x = '', y=빈도수, fill = 대표자연령)) +
  geom_bar(stat='identity', width=1) +
  coord_polar(theta = 'y', start=0) +
  scale_fill_manual(values = c('20대'='#4D1A80FF', '30대'='#4D1A80C6', '40대'='#4D1A808E', '50대' = '#4D1A8055')) +
  theme_void() +
  ggtitle('대표자 연령의 분포') +
  geom_col(color = 'black') +
  ## position_fill vs position_stack
  # 차트 내부 숫자 크기를 10으로 하는 경우
  geom_text(aes(label = c('20대: 22%', '30대: 28%', '40대: 31%', '50대: 19%')),
            position = position_stack(vjust = 0.5), size=5, fontface = 2) +
  labs(x='', y='') +
  #차트 제목 위치를 우측으로 옮기기
  theme(plot.title=element_text(hjust = 0.5)) +
  #차트 제목 크기를 조정하기
  theme(plot.title=element_text(size = 25.3)) +
  #차트 제목 색깔을 조정하기
  theme(plot.title=element_text(colour = 'black')) +
  #차트 legend범례 크기를 18로 하는 경우
  theme(legend.text = element_text(size = 18)) +
  theme(legend.title = element_text(size = 18)))---",

"자동차별 mpg 막대" = r"---(## piechart2: 자동차별 mpg -----------
library(ggplot2); library(aj412s)
mtcars$car = row.names(mtcars)
# 자동차별 mpg 그래프
p<-ggplot(mtcars, aes(x=car, y=mpg, fill=mpg)) +
  geom_histogram(stat='identity', width=0.8 ) +
  theme_light() +
  scale_fill_gradient(low='red', high='white', limits=c(5,40)) +
  theme(axis.title.y=element_text(angle=0)) +
  theme(axis.text.x = element_text(angle=45, vjust = 1, hjust=1))

print(p)
## mpg값의 범위가 5~40이므로 limits을 5~40으로 설정함)---",

"자동차별 mpg 원형" = r"---(## piechart2: 자동차별 mpg -----------
library(ggplot2); library(aj412s)
mtcars$car = row.names(mtcars)
# 자동차별 mpg 그래프
p<-ggplot(mtcars, aes(x=car, y=mpg, fill=mpg)) +
  geom_histogram(stat='identity', width=0.8 ) +
  theme_light() +
  scale_fill_gradient(low='red', high='white', limits=c(5,40)) +
  theme(axis.title.y=element_text(angle=0)) +
  theme(axis.text.x = element_text(angle=45, vjust = 1, hjust=1))

p + coord_polar())---",

"자동차별 mpg 원형 (정렬)" = r"---(## piechart2: 자동차별 mpg -----------
library(ggplot2); library(aj412s)
mtcars$car = row.names(mtcars)
# 자동차별 mpg 그래프
p<-ggplot(mtcars, aes(x=car, y=mpg, fill=mpg)) +
  geom_histogram(stat='identity', width=0.8 ) +
  theme_light() +
  scale_fill_gradient(low='red', high='white', limits=c(5,40)) +
  theme(axis.title.y=element_text(angle=0)) +
  theme(axis.text.x = element_text(angle=45, vjust = 1, hjust=1))

p + coord_polar() + aes(x=reorder(car, mpg)) +
  theme(axis.text.x = element_text(angle=-20)))---",

  # ================ 8. 그래프 나누기와 여러 그래프 ================
"facet_wrap" = r"---(# facet_wrap의 활용 --------
library(ggplot2)
발<-c(235,222,235, 241,251,226, 274,282,291, 260,272,282)
키<-c(142,163,163, 165,171,167, 174,179,161, 187,189,178)
성별<-c('남','남','남', '남','남','남', '여','여','여', '여','여','여')
Adata <- as.data.frame( cbind(발, 키, 성별))
p <- ggplot(Adata, aes(x=발, y=키) ) +
      geom_point(col='blueviolet', size=2, alpha=0.4) +
      labs(x='발크기', y='신장', title='성별에 따른 발크기와 신장') +
      facet_wrap(~성별)
p)---",

"Facet Wrap: singer" = r"---(# Facet Wrap : facet_wrap(~var, nrow=n) ------
library(ggplot2); library(lattice)   # singer 데이터
ggplot(data=singer, aes(x=height)) +
  geom_histogram() +
  facet_wrap(~voice.part, nrow=2))---",

"Facet Grid1" = r"---(# Facet Grid ------
# facet_grid(rowvar~colvar)
# facet_grid(rowvar~.)
# facet_grid(.~colvar)
library(ggplot2); library(car)   # Salaries 데이터
ggplot(Salaries, aes(x=yrs.since.phd, y=salary, color=rank, shape=rank)) +
  geom_point() +
  facet_grid(.~sex))---",

"Facet Grid2" = r"---(# Facet Grid2 ------
library(ggplot2); library(lattice)   # singer 데이터
ggplot(data=singer, aes(x=height, fill=voice.part)) +
  geom_density() +
  facet_grid(voice.part~.))---",

"Label 정의와 Facet Grid" = r"---(# Label Definition and Facet Grid -------
library(ggplot2)
mtcars$am <- factor( mtcars$am, levels=c(0,1),  labels=c('Automatic', 'Manual') )
mtcars$vs <- factor( mtcars$vs, levels=c(0,1), labels=c('V-Engine', 'Straight Engine') )
mtcars$cyl <- factor(mtcars$cyl)

ggplot(data=mtcars, aes(x=hp, y=mpg, shape=cyl, color=cyl)) +
  geom_point(size=3, alpha=0.3) +
  facet_grid(am~vs) +
  labs(title='Automobile Data by Engine Type', x='Horsepower', y='Miles Per Gallon'))---",

"gridExtra: 여러 그래프" = r"---(# gridExtra:: Multiple graphs per page ------
library(ggplot2); library(car)   # Salaries 데이터
library(gridExtra)
p1 <- ggplot(data=Salaries, aes(x=rank)) + geom_bar()
p2 <- ggplot(data=Salaries, aes(x=sex)) + geom_bar()
p3 <- ggplot(data=Salaries, aes(x=yrs.since.phd, y=salary)) + geom_point()
gridExtra::grid.arrange(p1, p2, p3, ncol=3))---",

  # ================ 9. 색상과 테마 ================
"색상: brewer palette" = r"---(# colors : Set1, Set2, Set3, Pastel1, Pastel2, Paired, Dark2, Accent ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(data=Salaries, aes(x=yrs.since.phd, y=salary, color=rank)) +
  scale_color_brewer(palette='Accent') +
  geom_point(size=2))---",

"색상: 직접 지정" = r"---(# colors : My definition ------
library(ggplot2); library(car)   # Salaries 데이터
ggplot(data=Salaries, aes(x=yrs.since.phd, y=salary, color=rank)) +
  scale_color_manual(values=c('orange', 'olivedrab', 'navy')) +
  geom_point(size=2))---",

"mytheme와 mycols 색상표" = paste0(theme_eg, r"---(library(aj412s)
par(mfrow=c(5,2), mar=c(1,1,2,1))
mycols(.81, .63, .20); title('노랑색  mycols(.81, .63, .20)')
mycols(.60, .16, .16); title('가넷색  mycols(.60, .16, .16)')
mycols(.31, .65, .28); title('초록색 MiddleGreen  mycols(.31, .65, .28)')
mycols(.98, .48, .31); title('Salmon  mycols(.98, .48, .31)')
mycols(.3, .05, .6);   title('보라색  mycols(.3, .05, .6)')
mycols(.20, .30, .80); title('파랑색  mycols(.20, .30, .80)')
mycols(.25, .41, .88); title('RoyalBlue  mycols(.25, .41, .88)')
mycols(0, 0, .55);     title('DarkBlue  mycols(0, 0, .55)')
mycols(.39, .58, .93); title('CornflowerBlue  mycols(.39, .58, .93)')
mycols(.275, .51, .706); title('SteelBlue  mycols(.275, .51, .706)'))---"),

  # ================ 10. 섬세한 그래프 (세부 꾸미기) ================
"섬세한 막대그래프1: 연령과 소비지출" = r"---(## 섬세한 막대그래프 그리기1  --------------------------
library(aj412s); library(dplyr); library(ggplot2); library(scales)

## 연령과 소비지출 --------------
Adata<-BasicData
cn<-quantile(Adata$expend, c(.2, .4, .6, .8)) # 20%, 40%, ...의 소비지출
cn
Adata<-mkgroup(Adata, expend, cn) # g_expend 생성됨
Bdata<-table(Adata$age, Adata$g_expend)
df<-as.data.frame(Bdata)
head(df)
colnames(df)<-c('대표자연령', '소비지출', '빈도수')
class_col(df)
df$대표자연령<-as.character(df$대표자연령)
df$소비지출<-as.character(df$소비지출)
# 그래프에 원하는 배열 순서대로  대표자연령에 A, B, C ...알파벳 포함
# 알파벳을 않붙이면 가나다라..순서대로 배열됨
# 연령대는 숫자이기 때문에 숫자 순서대로 정렬되므로 알파벳을 않붙여도 됨
df$대표자연령[df$대표자연령=='1']<-'<30대'
df$대표자연령[df$대표자연령=='2']<-'<40대'
df$대표자연령[df$대표자연령=='3']<-'<50대'
df$대표자연령[df$대표자연령=='4']<-'<60대'
df$대표자연령[df$대표자연령=='5']<-'<70대'
df$대표자연령[df$대표자연령=='6']<-'>70대'

df$소비지출[df$소비지출=='1']<-'<20.8만원'
df$소비지출[df$소비지출=='2']<-'<43.2만원'
df$소비지출[df$소비지출=='3']<-'<48.6만원'
df$소비지출[df$소비지출=='4']<-'<65.3만원'
df$소비지출[df$소비지출=='5']<-'>65.3만원'

ggplot(data=df) + theme_bw() +
  geom_bar(aes(x=대표자연령, y=빈도수, fill=소비지출),
           stat='identity', position='dodge', width=0.5 ) +
  scale_fill_manual(values = c( '<20.8만원' = '#4D1A801C',
                                '<43.2만원' ='#4D1A8055',
                                '<48.6만원'='#4D1A808E',
                                '<65.3만원'='#4D1A80C6',
                                '>65.3만원'='#4D1A80FF')) +
  # hjust지정없으면 맨 왼쪽에 배열
  theme(plot.title=element_text(hjust = 0.5)) +
  labs(x='대표자 연령', y='빈도수', title='소비지출액 분포') +
  theme(title=element_text(size= 30 , face='bold')) +
  # X축명(axis.title.x) 폰트 크기 + X축 숫자 크기(axis.text.x) 및 X축의 기울이기
  theme(axis.title.x = element_text(size= 25 ,face='bold')) +
  theme(axis.text.x=element_text(color='black', size=13, angle=-20, vjust=0.3)) +
  # Y축명(axis.title.y) 폰트 크기 + Y축 숫자 크기(axis.text.y)
  theme(axis.title.y = element_text(size= 25 ,face='bold')) +
  theme(axis.text.y=element_text(color='black', size=13)) +
  # Y축의 숫자를 3자리씩 끊어서 콤마를 표시
  scale_y_continuous(labels =scales:: comma) +
  # 범례의 타이틀 크기 및 범례 숫자 크기
  theme(legend.title = element_text(size = 15)) +
  theme(legend.text = element_text(size = 13)))---",

"섬세한 막대그래프2: 성별 학점" = r"---(## 섬세한 막대그래프 그리기2  ------------------
library(ggplot2); library(scales)
Adata<-StudyExhaust
tmp3<-table(Adata$gpa, Adata$gender)
tmp3<-as.data.frame(tmp3)
tmp3
colnames(tmp3)<-c('학점', '성별', 'freq')
tmp3$성별 <- factor(tmp3$성별, levels = c(0, 1), labels = c('여성', '남성'))

ggplot(data=tmp3, aes(x=학점, y=freq, fill=성별)) +
  theme_bw() +
  # 타이틀명 및 타이틀의 폰트 크기
  geom_bar(stat='identity', position='dodge', col='black') +
  labs(x='학점GPA', y='빈도수', title='성별에 따른 학점GPA') +
  theme(title=element_text(size= 20 , face='bold')) +
  # X축명(axis.title.x) 폰트 크기 + X축 숫자 크기(axis.text.x) 및 X축의 기울이기
  theme(axis.title.x = element_text(size= 15 ,face='bold')) +
  theme(axis.text.x=element_text(color='black', size=13, angle=-40, vjust=-.5)) +
  # Y축명(axis.title.y) 폰트 크기 + Y축 숫자 크기(axis.text.y)
  theme(axis.title.y = element_text(size= 15 ,face='bold')) +
  theme(axis.text.y=element_text(color='black', size=13)) +
  # Y축의 숫자를 3자리씩 끊어서 콤마를 표시
  scale_y_continuous(labels =scales:: comma) +
  # 범례의 타이틀 크기 및 범례 숫자 크기
  theme(legend.title = element_text(size = 15)) +
  theme(legend.text = element_text(size = 13)) +
  # 막대그래프의 색깔을 지정
  scale_fill_manual(values = c( '여성' = 'salmon', '남성' ='cyan4')))---",

"성별과 요일 막대그래프" = r"---(# 백그라운드를 만들어 지정하기 --------
## 데이터프레임 -------
df<-data.frame(
    id=c(1, 2, 3, 4, 5, 6, 7, 8),
    day=c('Mon', 'Mon', 'Tue', 'Tue', 'Tue', 'Wed', 'Wed', 'Wed'),
    gender=c('남','여','여','남','남','여','남','여'),
    expend=c(800, 1400, 2000, 1600, 1400, 1600, 1340, 1900),
    no.items=c(4, 3, 5, 10, 13, 6, 22, 9)  )

tmp<-table(df$day, df$gender)  # 범주형x범주형: 빈도수가 계산됨
tmp<-data.frame( t(tmp) )
colnames(tmp)<-c('Gender', 'Day', 'freq')
library(aj412s)
mycols(.01, .0, .01)

library(ggplot2)

mytheme <- theme(
    plot.background = element_rect(fill = '#1A00331C', color = 'black', size = 1), # 전체 플롯 배경 색
    panel.background = element_rect(fill = 'white', color = 'gray'), # 그래프 영역 배경 색
    panel.grid.major = element_line(color = '#0300031C', size = 0.5), # 주요 그리드 선
    panel.grid.minor = element_line(color = 'gray', size = 0.25, linetype = 'dashed'), # 보조 그리드 선
    panel.grid = element_line(color = 'black', size = 0.5), # 전체 그리드 선 색과 두께
    axis.title.x = element_text(size = 18, color = 'black', hjust=0.5), # X축 제목 스타일
    axis.title.y = element_text(size = 18, color = 'black', hjust=0.5), # Y축 제목 스타일
    plot.title = element_text(size = 20, color = 'black', hjust = 1, vjust = 2, face = 'bold'), # Title 조정
    plot.margin = margin(t = 20, r = 10, b = 10, l = 10), # Title 조정
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.position = 'right'  ## legend.position = 'none' OR 'bottom'
   )

p1<-ggplot(tmp, aes(x=Day, y=freq, fill=Gender)) +
    geom_bar(stat='identity', position='dodge', width=0.5 ) + # width는 막대그래프 넓이
    scale_fill_manual(values = c('#4D1A6655', '#4D1A66FF')) +
    theme(axis.text.x=element_text(angle=-40)) +
    labs(title='성별과 요일', x='요일', y='빈도수')
p1 + mytheme)---",

  # ================ 11. 고급 그래프 (보조축, 시계열, 패널) ================
"GDP와 실업률 (보조축)" = r"---(library(ggplot2)

mytheme <- theme(
    plot.background = element_rect(fill = '#1A00331C', color = 'black', size = 1), # 전체 플롯 배경 색
    panel.background = element_rect(fill = 'white', color = 'gray'), # 그래프 영역 배경 색
    panel.grid.major = element_line(color = '#0300031C', size = 0.5), # 주요 그리드 선
    panel.grid.minor = element_line(color = 'gray', size = 0.25, linetype = 'dashed'), # 보조 그리드 선
    panel.grid = element_line(color = 'black', size = 0.5), # 전체 그리드 선 색과 두께
    axis.title.x = element_text(size = 18, color = 'black', hjust=0.5), # X축 제목 스타일
    axis.title.y = element_text(size = 18, color = 'black', hjust=0.5), # Y축 제목 스타일
    plot.title = element_text(size = 20, color = 'black', hjust = 1, vjust = 2, face = 'bold'), # Title 조정
    plot.margin = margin(t = 20, r = 10, b = 10, l = 10), # Title 조정
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.position = 'right'  ## legend.position = 'none' OR 'bottom'
   )

year <- c(2021, 2022, 2023, 2024)
gdp <- c(130, 160, 140, 150)
unemployment <- c(0.05, 0.06, 0.055, 0.065)
data <- data.frame(year, gdp, unemployment)

# 보조 축을 위한 실업률 스케일 조정 (예: 실업률을 2000배 확대하여 시각화)
scale_factor <- 2000  # 큰값/작은값 = mean(data$gdp)/mean(data$unemployment)
p2<-ggplot(data, aes(x = year)) +
    geom_line(aes(y = gdp, color = 'GDP'), size = 1.2) +
    geom_line(aes(y = unemployment * scale_factor, color = 'Unemployment Rate'), size = 1.2) +
    scale_y_continuous(name = 'GDP', sec.axis = sec_axis(~./scale_factor, name = 'Unemployment Rate')) +
    scale_color_manual(values = c('GDP' = 'blue', 'Unemployment Rate' = 'red')) +
    labs(x = 'Year', color = 'Indicator', title = 'GDP와 실업률 추이')
p2 + mytheme)---",

"시계열: autoplot" = r"---(# 시계열분석 --------
library(forecast); library(ggplot2)
AccountBalance <- ts(AccountBalance, start=c(2015,1), frequency=4)
autoplot(AccountBalance[ ,c('export','profit')], facets=TRUE )  # forecast패키지)---",

"시계열: ggseasonplot" = r"---(# 시계열분석 --------
library(forecast); library(ggplot2)
AccountBalance <- ts(AccountBalance, start=c(2015,1), frequency=4)
ggseasonplot(AccountBalance[,'import'], year.labels = TRUE, year.labels.left=TRUE)  # forecast패키지)---",

"시계열: ggsubseriesplot" = r"---(# 시계열분석 --------
library(forecast); library(ggplot2)
AccountBalance <- ts(AccountBalance, start=c(2015,1), frequency=4)
ggsubseriesplot(AccountBalance[,'export'])  # forecast패키지)---",

"Panel Data: 기업별 평균" = r"---(# Panel Data --------
library(gplots); library(plm)
data('Grunfeld', package='plm', envir=environment())
Gdata<-Grunfeld
plotmeans(Gdata$inv~Gdata$firm))---",

"Panel Data: 연도별 평균" = r"---(# Panel Data --------
library(gplots); library(plm)
data('Grunfeld', package='plm', envir=environment())
Gdata<-Grunfeld
plotmeans(Gdata$inv~Gdata$year))---"
  )
  names(pages) <- paste0(seq_along(pages), ". ", names(pages))

  # ---- 필요한 패키지와 데이터 -----------------------------------------------
  check_packages <- function() {
    need <- c("ggplot2", "gplots", "plm", "forecast", "jmv", "dplyr", "ggthemes", "scales",
              "car", "carData", "lattice", "gridExtra", "scatr")
    miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
    if (length(miss)) install.packages(miss)
  }

  # 예제 데이터를 찾지 못한 경우에 쓰는 같은 구조의 가상 데이터
  fake_data <- function(name) {
    set.seed(22)
    walk <- function(n, start, sd, low) pmax(low, start + cumsum(rnorm(n, 0, sd)))
    switch(name,
      AccountBalance = {
        export <- round(walk(24, 140000, 8000, 90000))
        profit <- round(runif(24, 1000, 30000), 1)
        data.frame(index = rep(1:3, each = 8),
                   date = paste0(rep(2017:2022, each = 4), "Q", 1:4),
                   export = export, profit = profit, import = export - round(profit))
      },
      interest = {
        month <- seq(as.Date("2004-10-01"), by = "month", length.out = 230)
        data.frame(index = 1:230, Date = as.integer(format(month, "%Y%m")),
                   LoanInterest = round(pmin(9.5, walk(230, 5.6, 0.25, 2.8)), 2))
      },
      KoreaMacro = {
        month <- seq(as.Date("2008-01-01"), by = "month", length.out = 162)
        data.frame(unit = "대한민국", yearmonth = format(month, "%Y.%m"),
                   "환율" = round(walk(162, 1100, 20, 900), 2),
                   cd91 = round(walk(162, 4, 0.15, 0.5), 2),
                   "국고채3년물" = round(walk(162, 4, 0.15, 0.5), 2),
                   kospi = round(walk(162, 1750, 70, 1000), 2),
                   "경상수지" = round(rnorm(162, 4000, 3000), 1),
                   check.names = FALSE)
      })
  }

  # 실행 환경: 예제 데이터는 aj412s 패키지 -> aj412s/data 폴더 -> 가상 데이터 순서로 준비
  new_env <- function() {
    env <- new.env(parent = globalenv())
    has_pkg <- requireNamespace("aj412s", quietly = TRUE)
    env$mycols <- if (has_pkg) aj412s::mycols else function(a, b, c, my_col_number = 10) {
      cols <- grDevices::rgb(a, b, c, seq(0, 1, length = my_col_number))
      graphics::barplot(rep(1, my_col_number), space = 0, axes = FALSE, col = cols)
      cols
    }
    # comp22는 데이터를 이름으로 찾으므로, 실행 환경의 데이터를 볼 수 있게 연결
    if (has_pkg) {
      comp22 <- aj412s::comp22
      environment(comp22) <- env
      env$comp22 <- comp22
    }
    in_pkg <- if (has_pkg) utils::data(package = "aj412s")$results[, "Item"]
    for (name in c("AccountBalance", "interest", "KoreaMacro",
                   "BasicData", "line_ggplot_example", "StudyExhaust")) {
      files <- file.path(data_dir, paste0(name, c(".rda", ".RData", ".rdata")))
      file <- files[file.exists(files)][1]          # aj412s/data 폴더에서 찾기
      if (name %in% in_pkg) {
        utils::data(list = name, package = "aj412s", envir = env)
      } else if (!is.na(file)) {
        load(file, envir = env)
      } else {
        fake <- fake_data(name)
        if (!is.null(fake)) {
          assign(name, fake, envir = env)
          message(name, ": 데이터가 없어 가상 데이터를 만들어 사용합니다.")
        }
      }
    }
    env
  }

  # 명령문을 새 실행 환경에서 실행하고 마지막 그래프를 PNG로 저장
  draw_code <- function(text, width, height) {
    if (!requireNamespace("aj412s", quietly = TRUE))
      text <- gsub("library\\(aj412s\\)(; )?", "", text)
    env <- new_env()
    exprs <- parse(text = text, keep.source = FALSE, encoding = "UTF-8")
    file <- tempfile("e_graph_", fileext = ".png")
    grDevices::png(file, width = width, height = height, res = 96)
    dev <- grDevices::dev.cur()
    on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev))
    suppressWarnings(suppressPackageStartupMessages(
      for (e in exprs) {
        value <- withVisible(eval(e, env))
        if (value$visible) print(value$value)
      }
    ))
    grDevices::dev.off(dev)
    if (!file.exists(file)) stop("그래프를 그리는 명령문이 없습니다.")
    file
  }

  # ---- 팝업창 ---------------------------------------------------------------
  show_window <- function(...) {
    check_packages()
    library(tcltk)
    screen_w <- as.integer(tclvalue(tkwinfo("screenwidth", ".")))
    screen_h <- as.integer(tclvalue(tkwinfo("screenheight", ".")))
    width  <- max(500L, min(950L, as.integer(screen_w * 0.5)))
    height <- max(400L, min(700L, as.integer(screen_h * 0.7)))

    # 팝업 전체 너비: 좌측 코드 3/5, 우측 그림 2/5
    total_w <- min(screen_w - 60L, as.integer(round(width * 0.7 / 0.4)))
    gw      <- as.integer(total_w * 0.4) - 30L                 # 그림 너비 (우측 영역에 맞춤)
    gh      <- as.integer(round(gw * height / width))          # 그림 높이 (원래 가로세로 비율 유지)
    total_h <- min(screen_h - 100L, max(450L, gh + 110L))      # 팝업 전체 높이

    texts <- pages             # 페이지별 명령문 (수정한 내용을 보관)
    images <- list()           # 페이지별 마지막 실행 결과 PNG
    current <- 1L

    win <- tktoplevel()
    tkwm.title(win, "e_graph : R 명령문과 그래프 (명령문 수정 후 ▶ RUN)")

    top <- ttkframe(win, padding = 6)
    body <- ttkframe(win, padding = 6)
    tkpack(top, side = "top", fill = "x")
    tkpack(body, side = "top", fill = "both", expand = TRUE)

    choice <- tclVar(names(pages)[1])
    combo <- ttkcombobox(top, textvariable = choice, state = "readonly", width = 38, height = 30,
                         values = as.tclObj(names(pages)))

    left <- ttkframe(body)
    code <- tktext(left, width = 1, height = 1, wrap = "none", font = "Consolas 12",
                   undo = TRUE, autoseparators = TRUE, maxundo = -1)
    ys <- ttkscrollbar(left, orient = "vertical", command = function(...) tkyview(code, ...))
    xs <- ttkscrollbar(left, orient = "horizontal", command = function(...) tkxview(code, ...))
    tkconfigure(code, yscrollcommand = function(...) tkset(ys, ...),
                xscrollcommand = function(...) tkset(xs, ...))
    tkgrid(code, ys, sticky = "nsew")
    tkgrid(xs, sticky = "ew")
    tkgrid.rowconfigure(left, 0, weight = 1)
    tkgrid.columnconfigure(left, 0, weight = 1)

    graph <- ttklabel(body, anchor = "center")
    # 좌측(코드) : 우측(그림) = 3 : 2 (창 크기를 바꿔도 비율 유지)
    tkgrid(left,  row = 0, column = 0, sticky = "nsew")
    tkgrid(graph, row = 0, column = 1, sticky = "nsew", padx = 6)
    tkgrid.columnconfigure(body, 0, weight = 3, uniform = "cols")
    tkgrid.columnconfigure(body, 1, weight = 2, uniform = "cols")
    tkgrid.rowconfigure(body, 0, weight = 1)
    tkwm.geometry(win, paste0(total_w, "x", total_h))

    editor_text <- function() tclvalue(tkget(code, "1.0", "end-1c"))
    set_editor <- function(text) {
      tkdelete(code, "1.0", "end")
      tkinsert(code, "end", text)
      tcl(code, "edit", "reset")     # 페이지를 바꾼 것은 실행취소(Ctrl+Z) 대상에서 제외
    }

    photo <- NULL
    display <- function(file = NULL, message = "") {
      old <- photo
      if (is.null(file)) {
        photo <<- NULL
        tkconfigure(graph, image = "", wraplength = gw, text = message)
      } else {
        photo <<- tkimage.create("photo", file = file)
        tkconfigure(graph, image = photo, text = "")
      }
      if (!is.null(old)) tkimage.delete(old)
    }

    # 왼쪽 편집창의 명령문을 실행 (RUN)
    run <- function() {
      i <- current
      texts[[i]] <<- editor_text()
      tkconfigure(win, cursor = "watch")
      tcl("update", "idletasks")
      on.exit(tkconfigure(win, cursor = ""))
      error <- tryCatch({
        images[[names(pages)[i]]] <<- draw_code(texts[[i]], gw, gh)
        NULL
      }, error = function(e) conditionMessage(e))
      if (is.null(error)) {
        display(images[[names(pages)[i]]])
      } else {
        images[[names(pages)[i]]] <<- NULL
        message("e_graph 오류: ", error)
        display(message = paste0("그래프를 만들지 못했습니다 (", names(pages)[i], ")\n\n", error))
      }
      invisible(error)
    }

    show <- function(i) {
      texts[[current]] <<- editor_text()
      current <<- i
      tclvalue(choice) <- names(pages)[i]
      set_editor(texts[[i]])
      file <- images[[names(pages)[i]]]
      if (is.null(file)) run() else display(file)
    }

    step <- function(by) show(min(length(pages), max(1L, current + by)))
    restore <- function() {
      set_editor(pages[[current]])
      run()
    }
    copy <- function() {
      tkclipboard.clear()
      tkclipboard.append(editor_text())
    }

    tkpack(ttkbutton(top, text = "◀ 이전", command = function() step(-1L)), side = "left", padx = 3)
    tkpack(combo, side = "left", padx = 3)
    tkpack(ttkbutton(top, text = "다음 ▶", command = function() step(1L)), side = "left", padx = 3)
    tkpack(ttkbutton(top, text = "원래대로", command = restore), side = "left", padx = 3)
    tkpack(ttkbutton(top, text = "명령문 복사", command = copy), side = "left", padx = 3)
    tkpack(tkbutton(top, text = "▶ RUN", command = function() run(), bg = "#2E7D32", fg = "white",
                    activebackground = "#43A047", activeforeground = "white",
                    font = "Arial 10 bold", padx = 12), side = "left", padx = 12)
    tkpack(ttkbutton(top, text = "닫기", command = function() tkdestroy(win)), side = "right", padx = 3)

    tkbind(combo, "<<ComboboxSelected>>",
           function() show(match(tclvalue(choice), names(pages))))
    tkbind(win, "<F5>", function() run())
    # Ctrl+Enter: 실행 (break로 편집창에 줄바꿈이 들어가지 않게 함)
    run_key <- function() run()
    tcl("bind", code, "<Control-Return>", paste(.Tcl.callback(run_key), "; break"))

    set_editor(texts[[1]])
    run()
    tkraise(win)
    tkfocus(code)
    invisible(list(window = win, show = show, run = run, restore = restore,
                   code = code, graph = graph, pages = names(pages)))
  }

  # e_graph() 를 호출하면 팝업창을 실행
  show_window()
}
