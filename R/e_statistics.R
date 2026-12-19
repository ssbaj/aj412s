# e_statistics() : 통계분석 R 명령문을 팝업창에서 한 주제씩 설명
#   왼쪽: 설명과 명령문(수정 가능), 오른쪽: 실행 결과.  Ctrl+Enter : 블럭 지정 부분 또는 커서가 있는 명령문 실행
#   내용: 기초통계, 확률, t검정, 분산분석, 카이자승, 회귀분석, 로짓, 다항로짓
e_statistics <- function(explaining = 0) {

  if (explaining != 0) return(invisible(NULL))

  # page(제목, 설명, 명령문)
  page <- function(title, explain, code) list(title = title, explain = explain, code = code)

  pages <- list(

  page("기술통계 with desc22와 jmv",
r"---(desc22는 여러 변수의 기술통계를 한 번에 계산합니다.
freq는 빈도표(범주형 변수), bar는 막대그래프, hist는 히스토그램,
dens는 밀도곡선, violin은 바이올린 그림, skew와 kurt는 왜도와 첨도 옵션입니다.)---",

r"---(
library(aj412s); df<-BasicData

# 방법1:
desc22(df)

# 방법2:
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
  violin = TRUE)
  
)---"),

  page("기초: NA가 있는 자료의 통계량",
r"---(NA(미싱데이터)가 남아 있는 자료는 평균이나 표준편차가 NA로 계산됩니다.
na.rm=T를 지정하면 NA를 제외하고 계산합니다.)---",
r"---(
library(aj412s)
df<-BasicData

mean(df$inc, na.rm=T)
sd(df$inc, na.rm=T)

library(dplyr)
df %>% summarize(평균=mean(inc, na.rm=T), 표준편차=sd(inc, na.rm=T) )

)---"),

  page("확률: 경계값과 p값",
r"---(q로 시작하는 함수는 누적확률에 해당하는 경계값을,
p로 시작하는 함수는 검정통계량까지의 누적확률을 계산합니다.
따라서 오른쪽 꼬리의 p값은 1에서 누적확률을 빼서 구합니다.
양측검정의 p값은 2*(1-pt(abs(t), n-1))처럼 절댓값에 대한 꼬리확률의 2배입니다.
아래 숫자는 예시이므로 바꾸어 사용하세요.)---",
r"---(n <- 30; k <- 3

# t분포
qt(0.975, n-1)              # 경계값: qt(확률, n-1)
1-pt(1.96, n-1)              # p값: 1-pt(t검정통계량, n-1)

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
r"---(# aj412s의 BasicData 사용
library(aj412s); df<-BasicData

# t-test 수행 (mu = 비교하려는 특정 값)
# 양측검정 p값이 출력됨
t.test(df$debt, mu = 35))---"),

  page("t검정: 두 집단 평균 비교",
r"---(두 집단의 모평균이 같은지 검정합니다.
먼저 var.test()로 등분산 검정(F-test)을 합니다.
p-value > 0.05이면 등분산으로 보고 var.equal = TRUE를,
그렇지 않으면 var.equal = FALSE(기본값, Welch t-test)를 사용합니다.)---",
r"---(# aj412s의 BasicData 사용
library(aj412s); df<-BasicData

# 등분산 검정 수행 (F-test)
등분산검정결과 <- var.test(debt ~ gender, data = df)
등분산검정결과$p.value  # > 0.05 이면 등분산 => var.equal = TRUE

# 등분산인 경우
t.test(debt ~ gender, data=df, var.equal = T)

# 등분산이 아닌 경우: var.equal 옵션을 생략하거나 FALSE로 설정
t.test(debt ~ gender, data=df, var.equal = F))---"),

  page("분산분석: 데이터 생성",
r"---(세 집단 이상의 평균을 비교할 때에는 분산분석(ANOVA)을 사용)---",
r"---(# aj412s의 BasicData 사용
# inc: 소득, debt: 부채(연속형), debt2: 부채보유 여부, debt3: 부채 4종류

# 그룹 변수는 반드시 factor(범주형) 처리를 해주는 것이 편함
# 변수가 character면 factor지정 생략 가능
df$debt3 <- as.factor(df$debt3)

# p-value가 0.05보다 작으면 적어도 한 집단의 평균이 다르다
# 어느 집단끼리 다른지는 TukeyHSD() 사후검정으로 확인한다

anova_result <- aov(inc ~ debt3, data = df)

# 결과 요약 (F값과 p-value 확인)
summary(anova_result)

# 사후 검정 수행
TukeyHSD(anova_result)

# 분산분석: 그래프
# boxplot()으로 집단별 분포를 비교한다
# 상자의 가운데 선은 중위수이며, 상자는 25%~75% 구간을 나타낸다

boxplot(inc ~ debt3, data = df,
        main = '부채 유형별 가구 소득 비교',
        xlab = '부채', ylab = '가구소득',
        col = c('lightblue', 'lightgreen', 'pink', 'red'))
)---"),

  page("카이자승 검정: CrossTable()",
r"---(두 범주형 변수가 서로 독립인지 검정한다
gmodels 패키지의 CrossTable()에 chisq=TRUE를 지정한다
p-value가 0.05보다 작으면 두 변수는 서로 관련이 있다고 판단한다
성별과 부채유형이 관계가 있는지 조사한다)---",
r"---(library(gmodels); library(aj412s)
df<-BasicData
CrossTable(df$gender, df$debt3, chisq=TRUE)

# CrossTable()의 각 셀에는 위에서부터 다음 값이 표시된다
#   1) 셀 자료수
#   2) 카이자승값 (해당 셀의 기여분)
#   3) 셀 자료수 / 가로합
#   4) 셀 자료수 / 세로합
#   5) 셀 자료수 / 총자료수
)---"),

  page("회귀분석: formula 작성법",
r"---(lm()의 formula는 '종속변수 ~ 독립변수' 형식입니다.
 .  은 나머지 모든 변수, - 는 제외, : 는 상호작용항,
 *  는 각 변수와 상호작용항 모두를 뜻합니다.
I() 안의 수식은 계산한 결과를 하나의 변수로 사용합니다.)---",
r"---( library(aj412s) ; df<-BasicData

결과<-lm(소득~ . , data=df)                 # 모든 변수 선택

결과<-lm(소득~ . -1 - 학교소속감, data=df)  # 상수항(-1)과 변수 제외

결과<-lm(소득~ 학교소속감:성별, data=df)    # 상호작용항

결과<-lm(소득~ 학교소속감 * 성별, data=df)  # 모든 변수 + 모든 상호작용

결과<-lm(소득~ I(학업탈진+성별-10), data=df) # 괄호내 수식에 따라 변수 생성)---"),

  page("회귀분석: Wald test",
r"---(car 패키지의 linearHypothesis()는 회귀계수에 대한 선형 제약을 검정합니다.
가설은 등식(=)으로 작성하며, 여러 개를 지정하면 동시에 검정합니다.
가설에 쓰는 변수는 회귀모형에 포함되어 있어야 합니다.
library(car)를 불러오면 car의 logit()이 aj412s의 logit()을 가리므로 car:: 로 호출합니다.)---",
r"---(library(aj412s) ; df<-BasicData

fit<-lm(inc ~ debt + nfamily + gender, data=df)

summary(fit)

# 동시 검정. 각 변수의 계수가 3과 2인지 검정
- 귀무가설 H0: debt의 계수 = 3 그리고 nfamily의 계수 = 2
- 대립가설 H1: 두 등식 중 적어도 하나는 성립하지 않음

car::linearHypothesis(fit, c('debt=3', 'nfamily=2')) 


# 두 변수의 계수가 같은지를 검정

car::linearHypothesis(fit, c('debt=nfamily')) )---"),

  page("로짓: logit() 사용",
r"---(종속변수가 0/1인 경우에는 로지스틱 회귀분석(logit)을 사용합니다.
R의 원래 명령문 glm()은 길어서, 간단히 쓰도록 logit()을 만들었습니다.
두 명령문은 같은 결과를 냅니다. BasicData는 aj412s의 내장데이터입니다.)---",
r"---(library(gmodels); library(aj412s)
df<-BasicData

# 간단한 명령문
결과 <- logit(debt2 ~ conv + satprice + gender, data=df)

# 오리지널 명령문
결과 <- glm(debt2 ~ conv + satprice + gender, 
        family = binomial(link = 'logit'), data=df)

summary(결과))---"),

  page("로짓: subset 옵션",
r"---(subset 옵션으로 조건에 맞는 레코드만 골라 분석합니다.
여기서는 age가 5 이하이고 edu는 4 이하인 레코드만 사용합니다.
logit()에서는 조건의 변수를 df$변수명으로 지정해야 합니다.)---",
r"---(

library(gmodels); library(aj412s)
df<-BasicData

결과 <- logit(debt2 ~ conv + satprice + gender, data=df, subset=(age<=5 & edu<=4))

결과 <- glm(debt2 ~ conv + satprice + gender, 
            family = binomial(link = 'logit'),
            data=df, subset=(age<=5 & edu<=4)))---"),

  page("로짓: 확률 계산",
r"---(상수항에는 1, 각 독립변수에는 원하는 값을 지정해 회귀계수와 곱한 뒤 합합니다.
이 합(z)을 exp(z)/(1+exp(z))에 넣으면 확률이 됩니다.)---",
r"---(# 1=상수항, 3=conv, 4=satprice, 1=gender
아무거나1<-c(1, 3, 4, 1) 
sum(아무거나1*결과$coeff)

# 또는
아무거나3 <- sum(c(1,3,4,1)*결과$coeff)
tmp_exp <- exp(아무거나3)
부채보유_확률 <- tmp_exp / (1+tmp_exp) *100
부채보유_확률)---"),

  page("로짓: logit_prob()",
r"---(aj412s의 logit_prob()를 사용하면 확률을 간단히 계산할 수 있다
logit_prob의 첫 번째 인수는 로짓 결과, 두 번째 인수는 상수항을 포함한 변수값)---",
r"---(아무거나1<-c(1, 3, 4, 1)
logit_prob(결과, 아무거나1)

# 계산된 확률을 tmp란 변수에 저장
tmp <- logit_prob(결과, 아무거나1))---"),

  page("다항로짓: 데이터 생성",
r"---(종속변수의 범주가 3개 이상이면 다항로짓(multinomial logit)을 사용합니다.
연습용 가상 데이터 1,000개를 만듭니다.)---",
r"---(library(nnet); library(dplyr); library(aj412s)

set.seed(123)
n <- 1000
data <- data.frame(
  debt_type = sample(c('부채없음', '부채1', '부채2', '부채3'), n, replace = TRUE),
  gender = sample(c('남', '여'), n, replace = TRUE),
  age = sample(20:70, n, replace = TRUE),
  income = rnorm(n, mean = 5000, sd = 2000)
  ))---"),

  page("다항로짓: 종속변수의 base 지정",
r"---(relevel()로 기준 범주(base)를 지정한다
relevel()을 사용하려면 먼저 종속변수를 factor로 지정해야 한다)---",
r"---(data$debt_type <- as.factor(data$debt_type)
data$debt_type <- relevel(data$debt_type, ref = '부채없음'))---"),

  page("다항로짓: 모형 추정과 결과",
r"---(nnet 패키지의 multinom()으로 모형을 추정합니다.
summary_mlogit()은 범주별 계수, 표준오차, z값, p값을 정리해 보여줍니다.
각 계수는 기준 범주(부채없음)와 비교한 값입니다.)---",
r"---(# multinom fitting model
library(nnet); library(aj412s)
result <- multinom(debt_type ~ age + income, data = data )

# Result
summary_mlogit(result))---"),

  page("다항로짓: 확률 변화 계산을 위한 Simulation",
r"---(다른 변수는 고정하고 소득만 바꾼 새 데이터를 만든 뒤,
mlogit_prob()로 범주별 확률이 어떻게 변하는지 계산합니다.)---",
r"---(# 소득에 따른 확률 변화를 확인하기 위한 예제 데이터

new_data <- data.frame(
  gender = rep('남', 61),
  age = rep(30, 61),
  income = seq(2000, 8000, (8000-2000)/(61-1))
  )

# calculating probabilities
prob_result <- mlogit_prob(result, new_data)

# Printing results
print(prob_result))---"),

    page("자료의 Sampling",
r"---(sample()로 자료에서 일부를 무작위로 뽑습니다.
nrow(Adata)개의 행 번호 중 6개를 뽑으며, replace=F는 같은 번호를 다시 뽑지 않는 비복원추출입니다.)---",
r"---(

index<-sample(nrow(Adata), 6, replace=F)
Adata[index , ]

)---")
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
  tkwm.title(win, "e_statistics : 통계분석 R 명령문 (Ctrl+Enter 실행)")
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
