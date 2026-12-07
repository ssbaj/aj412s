# e_statistics() : 통계분석 R 명령문을 팝업창에서 한 주제씩 설명
#   Next ▶ : 다음 설명,  ◀ Prev : 이전 설명,  목록 : 원하는 주제로 이동
#   복사: '■ 설명' / '■ 명령문' 제목을 클릭하면 그 블록 전체가 선택됨 -> Ctrl+C
#         (드래그 선택, 우클릭 메뉴, '설명 복사'/'명령문 복사'/'본문 전체 복사' 버튼도 가능)
#   Alt+←/→ : 이전/다음 설명 (본문을 클릭한 뒤에는 ←/→ 가 본문 안에서의 이동에 쓰임)
#   내용: 기초통계, 확률, t검정, 분산분석, 카이자승, 회귀분석, 로짓, 다항로짓
e_statistics <- function(explaining = 0) {

  if (explaining != 0) return(invisible(NULL))

  # page(제목, 설명, 명령문)
  page <- function(title, explain, code) list(title = title, explain = explain, code = code)

  pages <- list(

  page("기초: 자료의 Sampling",
r"---(sample()로 자료에서 일부를 무작위로 뽑습니다.
nrow(Adata)개의 행 번호 중 6개를 뽑으며, replace=F는 같은 번호를 다시 뽑지 않는 비복원추출입니다.)---",
r"---(index<-sample(nrow(Adata), 6, replace=F)
Adata[index , ])---"),

  page("기초: NA가 있는 자료의 통계량",
r"---(NA(미싱데이터)가 남아 있는 자료는 평균이나 표준편차가 NA로 계산됩니다.
na.rm=T를 지정하면 NA를 제외하고 계산합니다.)---",
r"---(mean(df$inc, na.rm=T)
sd(df$inc, na.rm=T)

library(dplyr)
df %>% summarize(평균=mean(inc, na.rm=T)))---"),

  page("기초: 기술통계 with jmv",
r"---(desc22()는 여러 변수의 기술통계를 한 번에 계산합니다.
freq는 빈도표(범주형 변수), bar는 막대그래프, hist는 히스토그램,
dens는 밀도곡선, violin은 바이올린 그림, skew와 kurt는 왜도와 첨도 옵션입니다.)---",
r"---(library(aj412s)
df<-BasicData
df$gender<-as.factor(df$gender)

방법1:
desc22(df)

방법2:
library(jmv)
jmv::descriptives(
  data = df,
  vars = c(expend, debt),
  skew = FALSE,
  kurt = FALSE,
  freq = TRUE,
  bar = TRUE,
  dens = TRUE,
  hist = TRUE,
  violin = TRUE))---"),

  page("확률: 경계값과 p값",
r"---(q로 시작하는 함수는 누적확률에 해당하는 경계값을,
p로 시작하는 함수는 검정통계량까지의 누적확률을 계산합니다.
따라서 오른쪽 꼬리의 p값은 1에서 누적확률을 빼서 구합니다.
양측검정의 p값은 2*(1-pt(abs(t), n-1))처럼 절댓값에 대한 꼬리확률의 2배입니다.
아래 숫자는 예시이므로 바꾸어 사용하세요.)---",
r"---(n <- 30; k <- 3

# t분포
qt(0.975, n-1)              # 경계값: qt(확률, n-1)
1-pt(2.1, n-1)              # p값: 1-pt(t검정통계량, n-1)

# 카이자승분포
qchisq(0.95, 2)             # 경계값: qchisq(확률, 자유도)
1-pchisq(7.5, 2)            # p값: 1-pchisq(카이자승_검정통계량, 자유도)

# F분포
qf(0.95, k-1, n-k)          # 경계값: qf(확률, 자유도1, 자유도2)
1-pf(4.2, k-1, n-k)         # p값: 1-pf(F검정통계량, k-1, n-k)

# 정규분포
pnorm(1.96)                 # 확률: pnorm(z검정통계량)
qnorm(0.975)                # 경계값: qnorm(확률)
1-pnorm(1.96)               # p값: 1-pnorm(z검정통계량))---"),

  page("t검정: 모평균 1개 (One sample t-test)",
r"---(표본의 평균이 특정한 값(mu)과 같은지 검정합니다.
귀무가설은 '모평균 = mu'이며, p-value가 0.05보다 작으면 귀무가설을 기각합니다.)---",
r"---(# 가상의 데이터 생성 (학생 10명의 키)
heights <- c(172, 178, 176, 180, 171, 174, 179, 175, 173, 177)

# t-test 수행 (mu = 비교하려는 특정 값)
t.test(heights, mu = 175))---"),

  page("t검정: 두 집단 평균 비교",
r"---(두 집단의 모평균이 같은지 검정합니다.
먼저 var.test()로 등분산 검정(F-test)을 합니다.
p-value > 0.05이면 등분산으로 보고 var.equal = TRUE를,
그렇지 않으면 var.equal = FALSE(기본값, Welch t-test)를 사용합니다.)---",
r"---(# 가상의 데이터 생성
group_A <- c(80, 85, 88, 90, 92)
group_B <- c(70, 75, 78, 80, 82)

# 등분산 검정 수행 (F-test)
등분산검정결과 <- var.test(group_A, group_B)
등분산검정결과$p.value      # > 0.05 이면 등분산 => var.equal = TRUE

# 등분산인 경우
t.test(group_A, group_B, var.equal = TRUE)

# 등분산이 아닌 경우: var.equal 옵션을 생략하거나 FALSE로 설정
t.test(group_A, group_B, var.equal = FALSE))---"),

  page("t검정: Formula 방식",
r"---(자료가 data.frame이면 '값 ~ 그룹' 형식의 formula를 사용합니다.
등분산 검정도 같은 formula로 할 수 있습니다.)---",
r"---(# 예시 데이터 프레임
df <- data.frame(
  score = c(80, 85, 90, 70, 75, 78),
  class = c('A', 'A', 'A', 'B', 'B', 'B')
  )

# 등분산 검정
var.test(score ~ class, data = df)

# 공식(Formula) 방식 사용: 값 ~ 그룹
t.test(score ~ class, data = df, var.equal = TRUE)
t.test(score ~ class, data = df, var.equal = FALSE))---"),

  page("분산분석: 데이터 생성",
r"---(세 집단 이상의 평균을 비교할 때에는 분산분석(ANOVA)을 사용합니다.
측정값(height) 변수와 집단(fertilizer) 변수를 가진 data.frame을 만듭니다.)---",
r"---(# 그룹별로 각각 평균이 약 11, 15, 20인 데이터를 생성
group_A <- c(10, 12, 11, 13, 10)
group_B <- c(14, 16, 15, 17, 15)
group_C <- c(20, 22, 19, 21, 20)

# 분석하기 좋게 데이터 프레임으로 합침
df <- data.frame(
  height = c(group_A, group_B, group_C),
  fertilizer = rep(c('A', 'B', 'C'), each = 5)
  )

# 그룹 변수는 반드시 factor(범주형) 처리를 해주는 것이 편함
df$fertilizer <- as.factor(df$fertilizer))---"),

  page("분산분석: ANOVA와 사후검정",
r"---(aov()로 분산분석 모형을 만들고 summary()에서 F값과 p-value를 확인합니다.
p-value가 0.05보다 작으면 적어도 한 집단의 평균이 다릅니다.
어느 집단끼리 다른지는 TukeyHSD() 사후검정으로 확인합니다.)---",
r"---(# ANOVA 모델 생성
anova_result <- aov(height ~ fertilizer, data = df)

# 결과 요약 (F값과 p-value 확인)
summary(anova_result)

# 사후 검정 수행
TukeyHSD(anova_result))---"),

  page("분산분석: 그래프",
r"---(boxplot()으로 집단별 분포를 비교합니다.
상자의 가운데 선은 중위수이며, 상자는 25%~75% 구간을 나타냅니다.)---",
r"---(boxplot(height ~ fertilizer, data = df,
        main = '비료 종류별 식물 성장 비교',
        xlab = '비료 종류', ylab = '성장 높이',
        col = c('lightblue', 'lightgreen', 'pink')))---"),

  page("분산분석: 가정 확인",
r"---(분산분석은 잔차의 정규성과 집단간 등분산을 가정합니다.
두 검정 모두 p-value > 0.05이면 가정을 만족한다고 봅니다.)---",
r"---(# 잔차(오차)에 대한 정규성 검정
shapiro.test(resid(anova_result))

# 등분산 검정
bartlett.test(height ~ fertilizer, data = df))---"),

  page("카이자승 검정: CrossTable()",
r"---(두 범주형 변수가 서로 독립인지 검정합니다.
gmodels 패키지의 CrossTable()에 chisq=TRUE를 지정합니다.
p-value가 0.05보다 작으면 두 변수는 서로 관련이 있다고 판단합니다.
Data30_Chisq 자리에는 분석할 데이터셋을 지정하세요.)---",
r"---(library(gmodels)
df<-Data30_Chisq
CrossTable(df$gender, df$smoking, chisq=TRUE))---"),

  page("카이자승 검정: 결과표 읽기",
r"---(CrossTable()의 각 셀에는 위에서부터 다음 값이 표시됩니다.
  1) 셀 자료수
  2) 카이자승값 (해당 셀의 기여분)
  3) 셀 자료수 / 가로합
  4) 셀 자료수 / 세로합
  5) 셀 자료수 / 총자료수
아래는 예제 데이터로 바로 실행해 볼 수 있는 명령문입니다.)---",
r"---(library(gmodels)
CrossTable(mtcars$am, mtcars$vs, chisq=TRUE))---"),

  page("회귀분석: formula 작성법",
r"---(lm()의 formula는 '종속변수 ~ 독립변수' 형식입니다.
 .  은 나머지 모든 변수, - 는 제외, : 는 상호작용항,
 *  는 각 변수와 상호작용항 모두를 뜻합니다.
I() 안의 수식은 계산한 결과를 하나의 변수로 사용합니다.)---",
r"---(결과<-lm(소득~ . , data=Ada)                 # 모든 변수 선택
결과<-lm(소득~ . -1 - 학교소속감, data=Ada)  # 상수항(-1)과 변수 제외
결과<-lm(소득~ 학교소속감:성별, data=Ada)    # 상호작용항
결과<-lm(소득~ 학교소속감 * 성별, data=Ada)  # 모든 변수 + 모든 상호작용
결과<-lm(소득~ I(학업탈진+성별-10), data=Ada) # 괄호내 수식에 따라 변수 생성)---"),

  page("회귀분석: Wald test",
r"---(car 패키지의 linearHypothesis()는 회귀계수에 대한 선형 제약을 검정합니다.
가설은 등식(=)으로 작성하며, 여러 개를 지정하면 동시에 검정합니다.
가설에 쓰는 변수는 회귀모형에 포함되어 있어야 합니다.
library(car)를 불러오면 car의 logit()이 aj412s의 logit()을 가리므로 car:: 로 호출합니다.)---",
r"---(fit<-lm(inc~debt+house+spouse2, data=Adata)
car::linearHypothesis(fit, c('debt=3', 'spouse2+debt=10'))   # 동시 검정
car::linearHypothesis(fit, c('debt=spouse2'))                # 두 계수가 같은가)---"),

  page("로짓: logit() 사용",
r"---(종속변수가 0/1인 경우에는 로지스틱 회귀분석(logit)을 사용합니다.
R의 원래 명령문 glm()은 길어서, 간단히 쓰도록 logit()을 만들었습니다.
두 명령문은 같은 결과를 냅니다. BasicData는 aj412s의 내장데이터입니다.)---",
r"---(library(gmodels); library(aj412s2)
df<-BasicData

# 간단한 명령문
결과 <- logit(debt2 ~ conv + satprice + gender, data=df)

# 오리지널 명령문
결과 <- glm(debt2 ~ conv + satprice + gender, family = binomial(link = 'logit'), data=df)

summary(결과))---"),

  page("로짓: subset 옵션",
r"---(subset 옵션으로 조건에 맞는 레코드만 골라 분석합니다.
여기서는 age가 5 이하이고 edu는 4 이하인 레코드만 사용합니다.
logit()에서는 조건의 변수를 df$변수명으로 지정해야 합니다.)---",
r"---(결과 <- logit(debt2 ~ conv + satprice + gender, data=df, subset=(df$age<=5 & df$edu<=4))

결과 <- glm(debt2 ~ conv + satprice + gender, family = binomial(link = 'logit'),
            data=df, subset=(age<=5 & edu<=4)))---"),

  page("로짓: 확률 계산",
r"---(상수항에는 1, 각 독립변수에는 원하는 값을 지정해 회귀계수와 곱한 뒤 합합니다.
이 합(z)을 exp(z)/(1+exp(z))에 넣으면 확률이 됩니다.)---",
r"---(아무거나1<-c(1, 3, 4, 1)      # 1=상수항, 3=conv, 4=satprice, 1=gender
아무거나2<-결과$coeff
sum(아무거나1*아무거나2)

# 또는,
아무거나3 <- sum(c(1,3,4,1)*결과$coeff)
Result_exp <- exp(아무거나3)
부채보유_확률 <- Result_exp/(1+Result_exp)*100
부채보유_확률)---"),

  page("로짓: logit_prob()",
r"---(aj412s의 logit_prob()를 사용하면 확률을 간단히 계산할 수 있습니다.
첫 번째 인수는 로짓 결과, 두 번째 인수는 상수항을 포함한 변수값입니다.)---",
r"---(아무거나1<-c(1, 3, 4, 1)
logit_prob(결과, 아무거나1)

# 계산된 확률을 tmp란 변수에 저장
tmp<-logit_prob(결과, 아무거나1))---"),

  page("다항로짓: 데이터 생성",
r"---(종속변수의 범주가 3개 이상이면 다항로짓(multinomial logit)을 사용합니다.
연습용 가상 데이터 1,000개를 만듭니다.)---",
r"---(library(nnet); library(dplyr); library(aj412s2)

set.seed(123)
n <- 1000
data <- data.frame(
  debt_type = sample(c('부채없음', '부채1', '부채2', '부채3'), n, replace = TRUE),
  gender = sample(c('남', '여'), n, replace = TRUE),
  age = sample(20:70, n, replace = TRUE),
  income = rnorm(n, mean = 5000, sd = 2000)
  ))---"),

  page("다항로짓: 종속변수의 base 지정",
r"---(relevel()로 기준 범주(base)를 지정합니다.
relevel()을 사용하려면 먼저 종속변수를 factor로 지정해야 합니다.)---",
r"---(data$debt_type <- as.factor(data$debt_type)
data$debt_type <- relevel(data$debt_type, ref = '부채없음'))---"),

  page("다항로짓: 모형 추정과 결과",
r"---(nnet 패키지의 multinom()으로 모형을 추정합니다.
summary_mlogit()은 범주별 계수, 표준오차, z값, p값을 정리해 보여줍니다.
각 계수는 기준 범주(부채없음)와 비교한 값입니다.)---",
r"---(# multinom fitting model
result <- multinom(debt_type ~ age + income, data = data )

# Result
summary_mlogit(result))---"),

  page("다항로짓: 확률 변화 계산",
r"---(다른 변수는 고정하고 소득만 바꾼 새 데이터를 만든 뒤,
mlogit_prob()로 범주별 확률이 어떻게 변하는지 계산합니다.)---",
r"---(# 소득에 따른 확률 변화를 확인하기 위한 예제 데이터
new_data <- data.frame(
  gender = rep('남', 61),
  age = rep(30, 61),
  income = seq(2000, 8000, 100)
  )

# calculating probabilities
prob_result <- mlogit_prob(result, new_data)

# Printing results
print(prob_result))---")
  )

  # ---- 팝업창 ---------------------------------------------------------------
  if (!requireNamespace("tcltk", quietly = TRUE)) stop("tcltk 패키지를 사용할 수 없습니다.")

  n <- length(pages)
  titles <- paste0(seq_len(n), ". ", vapply(pages, function(p) p$title, character(1)))
  current <- 1L

  win <- tcltk::tktoplevel()
  tcltk::tkwm.title(win, "e_statistics : 통계분석 R 명령문 설명")

  top <- tcltk::ttkframe(win, padding = 6)
  bottom <- tcltk::ttkframe(win, padding = 6)
  body <- tcltk::ttkframe(win, padding = 6)
  tcltk::tkpack(top, side = "top", fill = "x")
  tcltk::tkpack(bottom, side = "bottom", fill = "x")
  tcltk::tkpack(body, side = "top", fill = "both", expand = TRUE)

  choice <- tcltk::tclVar(titles[1])
  combo <- tcltk::ttkcombobox(top, textvariable = choice, state = "readonly", width = 50,
                              height = 25, values = tcltk::as.tclObj(titles))
  counter <- tcltk::ttklabel(top, text = "")
  tcltk::tkpack(tcltk::ttklabel(top, text = "목록"), side = "left", padx = 3)
  tcltk::tkpack(combo, side = "left", padx = 3)
  tcltk::tkpack(counter, side = "right", padx = 6)

  view <- tcltk::tktext(body, width = 90, height = 30, wrap = "none",
                        font = "Consolas 11", padx = 10, pady = 8)
  ys <- tcltk::ttkscrollbar(body, orient = "vertical",
                            command = function(...) tcltk::tkyview(view, ...))
  xs <- tcltk::ttkscrollbar(body, orient = "horizontal",
                            command = function(...) tcltk::tkxview(view, ...))
  tcltk::tkconfigure(view, yscrollcommand = function(...) tcltk::tkset(ys, ...),
                     xscrollcommand = function(...) tcltk::tkset(xs, ...))
  tcltk::tkgrid(view, ys, sticky = "nsew")
  tcltk::tkgrid(xs, sticky = "ew")
  tcltk::tkgrid.rowconfigure(body, 0, weight = 1)
  tcltk::tkgrid.columnconfigure(body, 0, weight = 1)

  tcltk::tktag.configure(view, "title", font = "Arial 15 bold", foreground = "#0D47A1",
                         spacing3 = 10)
  tcltk::tktag.configure(view, "head", font = "Arial 11 bold", foreground = "#E65100",
                         spacing1 = 8, spacing3 = 4)
  tcltk::tktag.configure(view, "head_explain", underline = TRUE)   # 클릭하면 해당 블록 선택
  tcltk::tktag.configure(view, "head_code", underline = TRUE)
  tcltk::tktag.configure(view, "explain", font = "Arial 11", spacing3 = 3)
  tcltk::tktag.configure(view, "code", background = "#F1F3F4", foreground = "#1B5E20",
                         lmargin1 = 12, lmargin2 = 12)
  # 명령문(code) 태그의 배경/글자색이 선택 표시를 가리지 않도록 sel 태그를 맨 위로 올림
  tcltk::tkconfigure(view, selectbackground = "#1976D2", selectforeground = "white",
                     inactiveselectbackground = "#1976D2")
  tcltk::tcl(view, "tag", "raise", "sel")

  show <- function(i) {
    i <- min(n, max(1L, as.integer(i)))
    current <<- i
    p <- pages[[i]]
    tcltk::tclvalue(choice) <- titles[i]
    # 위젯은 항상 normal 상태로 두어 마우스 선택/Ctrl+C 복사가 가능하게 함
    # (수정 방지는 아래 <Key> 바인딩에서 처리)
    tcltk::tkdelete(view, "1.0", "end")
    tcltk::tkinsert(view, "end", paste0(titles[i], "\n"), "title")
    tcltk::tkinsert(view, "end", "■ 설명\n", "head head_explain")
    tcltk::tkinsert(view, "end", paste0(p$explain, "\n"), "explain")
    tcltk::tkinsert(view, "end", "■ 명령문\n", "head head_code")
    tcltk::tkinsert(view, "end", paste0(p$code, "\n"), "code")
    tcltk::tkmark.set(view, "insert", "1.0")
    tcltk::tkyview(view, "moveto", 0)
    tcltk::tkconfigure(counter, text = paste(i, "/", n))
    tcltk::tkconfigure(prev_button, state = if (i == 1L) "disabled" else "normal")
    tcltk::tkconfigure(next_button, state = if (i == n) "disabled" else "normal")
    invisible(i)
  }

  next_page <- function() show(current + 1L)
  prev_page <- function() show(current - 1L)
  to_clipboard <- function(text) {
    tcltk::tkclipboard.clear()
    tcltk::tkclipboard.append(text)
  }
  copy_explain <- function() to_clipboard(pages[[current]]$explain)    # 설명문 블록
  copy_code <- function() to_clipboard(pages[[current]]$code)          # 명령문 블록
  copy_all  <- function() to_clipboard(                                # 본문 전체
    tcltk::tclvalue(tcltk::tkget(view, "1.0", "end-1c")))
  copy_selection <- function() {                                       # 선택한 부분
    tcltk::tkfocus(view)
    tcltk::tcl("event", "generate", view, "<<Copy>>")
  }
  # 설명문/명령문 블록 전체를 선택(하이라이트) -> Ctrl+C 로 복사
  select_block <- function(tag) {
    r <- as.character(tcltk::tcl(view, "tag", "ranges", tag))
    if (length(r) < 2) return(invisible(NULL))
    tcltk::tkfocus(view)
    tcltk::tktag.remove(view, "sel", "1.0", "end")
    tcltk::tktag.add(view, "sel", r[1], r[2])
    tcltk::tcl(view, "tag", "raise", "sel")
    tcltk::tksee(view, r[1])
    invisible(NULL)
  }
  # 클릭 처리가 끝난 뒤(기본 클릭 동작이 선택을 지우므로) 블록을 선택
  select_block_later <- function(tag) tcltk::tcl("after", 10, function() select_block(tag))
  tcltk::tktag.bind(view, "head_explain", "<Button-1>", function() select_block_later("explain"))
  tcltk::tktag.bind(view, "head_code", "<Button-1>", function() select_block_later("code"))
  for (tg in c("head_explain", "head_code")) {
    tcltk::tktag.bind(view, tg, "<Enter>", function() tcltk::tkconfigure(view, cursor = "hand2"))
    tcltk::tktag.bind(view, tg, "<Leave>", function() tcltk::tkconfigure(view, cursor = "xterm"))
  }

  select_all <- function() {
    tcltk::tkfocus(view)
    tcltk::tktag.add(view, "sel", "1.0", "end")
  }

  # 본문은 선택/복사만 가능하고, 내용 수정은 막음
  #  - 이동키, Ctrl(Cmd)+A/C 는 허용, 그 외 키 입력은 차단
  tcltk::tkbind(view, "<Key>", paste0(
    "if {[lsearch {Left Right Up Down Home End Prior Next Shift_L Shift_R ",
    "Control_L Control_R Alt_L Alt_R Meta_L Meta_R Command} %K] < 0 && ",
    "!(((%s & 12) != 0) && [lsearch {a c A C} %K] >= 0)} {break}"))
  for (ev in c("<<Paste>>", "<<Cut>>", "<<PasteSelection>>", "<<Clear>>",
               "<<Undo>>", "<<Redo>>"))
    tcltk::tkbind(view, ev, "break")

  # 마우스 오른쪽 버튼 메뉴
  ctx_menu <- tcltk::tkmenu(view, tearoff = FALSE)
  tcltk::tkadd(ctx_menu, "command", label = "선택한 부분 복사 (Ctrl+C)", command = copy_selection)
  tcltk::tkadd(ctx_menu, "command", label = "전체 선택 (Ctrl+A)", command = select_all)
  tcltk::tkadd(ctx_menu, "separator")
  tcltk::tkadd(ctx_menu, "command", label = "설명문 블록 선택", command = function() select_block("explain"))
  tcltk::tkadd(ctx_menu, "command", label = "명령문 블록 선택", command = function() select_block("code"))
  tcltk::tkadd(ctx_menu, "separator")
  tcltk::tkadd(ctx_menu, "command", label = "설명문 복사", command = copy_explain)
  tcltk::tkadd(ctx_menu, "command", label = "명령문 복사", command = copy_code)
  tcltk::tkadd(ctx_menu, "command", label = "본문 전체 복사", command = copy_all)
  popup_menu <- function(X, Y) tcltk::tcl("tk_popup", ctx_menu, as.integer(X), as.integer(Y))
  tcltk::tkbind(view, "<Button-3>", popup_menu)
  tcltk::tkbind(view, "<Button-2>", popup_menu)          # macOS
  tcltk::tkbind(view, "<Control-Button-1>", popup_menu)  # macOS

  prev_button <- tcltk::ttkbutton(bottom, text = "◀ Prev", command = prev_page)
  next_button <- tcltk::ttkbutton(bottom, text = "Next ▶", command = next_page)
  tcltk::tkpack(next_button, side = "right", padx = 3)
  tcltk::tkpack(prev_button, side = "right", padx = 3)
  tcltk::tkpack(tcltk::ttkbutton(bottom, text = "설명 복사", command = copy_explain),
                side = "left", padx = 3)
  tcltk::tkpack(tcltk::ttkbutton(bottom, text = "명령문 복사", command = copy_code),
                side = "left", padx = 3)
  tcltk::tkpack(tcltk::ttkbutton(bottom, text = "본문 전체 복사", command = copy_all),
                side = "left", padx = 3)
  tcltk::tkpack(tcltk::ttkbutton(bottom, text = "닫기",
                                 command = function() tcltk::tkdestroy(win)),
                side = "left", padx = 3)

  tcltk::tkbind(combo, "<<ComboboxSelected>>",
                function() show(match(tcltk::tclvalue(choice), titles)))
  # 본문(view)에 포커스가 있으면 방향키는 본문 안에서의 이동/선택에 사용
  text_has_focus <- function() identical(tcltk::tclvalue(tcltk::tkfocus()), as.character(view$ID))
  tcltk::tkbind(win, "<Right>", function() if (!text_has_focus()) next_page())
  tcltk::tkbind(win, "<Left>", function() if (!text_has_focus()) prev_page())
  tcltk::tkbind(win, "<Return>", function() if (!text_has_focus()) next_page())
  tcltk::tkbind(win, "<Alt-Right>", next_page)   # 어디서든 다음/이전 설명
  tcltk::tkbind(win, "<Alt-Left>", prev_page)

  show(1L)
  tcltk::tkraise(win)
  tcltk::tkfocus(next_button)

  invisible(list(window = win, show = show, view = view, pages = titles,
                 next_button = next_button, prev_button = prev_button))
}
