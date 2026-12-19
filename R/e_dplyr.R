# e_dplyr() : dplyr 명령문을 팝업창에서 한 주제씩 설명
#   왼쪽: 설명과 명령문(수정 가능), 오른쪽: 실행 결과.  Ctrl+Enter : 블럭 지정 부분 또는 커서가 있는 명령문 실행
#   Alt+←/→ : 이전/다음 설명
e_dplyr <- function(explaining = 0) {

  if (explaining != 0) return(invisible(NULL))

  # page(제목, 설명, 명령문)
  page <- function(title, explain, code) list(title = title, explain = explain, code = code)

  pages <- list(

  page("예제 데이터 만들기",
r"---(뒤의 설명에서 사용할 가상의 설문 데이터를 만듭니다.
이 페이지의 명령문을 먼저 실행하면 이어지는 예제를 그대로 실행할 수 있습니다.
%>%는 앞의 결과를 다음 함수에 넘겨주는 파이프 연산자입니다.)---",
r"---(library(dplyr)

## 예제 데이터 만들기 ------
df <- data.frame(
  id     = 1:8,
  브랜드 = c('KIA', 'HD', 'GM', 'KIA', 'HD', 'GM', 'KIA', 'HD'),
  성별   = c('남', '여', '남', '여', '남', '여', '남', '여'),
  연령대 = c(20, 30, 40, 20, 50, 30, 40, 50),
  conv   = c(3, NA, 2, 1, 4, 5, 3, 2),
  편의성 = c(4, 3, 2, 5, 4, 1, 3, 2),
  v1     = c(1, 2, 3, 4, 5, 1, 2, 3)
  )
  
  df2 %>% group_by(브랜드) %>% summarize(편의성평균=mean(conv,na.rm=T), 자료수=n(), .groups='drop')  

  df3 <- df %>% select(브랜드, 성별)  
)---"),

  page("filter()와 grepl(): 예제 데이터",
r"---(문자열 검색 예제에 사용할 가상의 아파트 거래 데이터(apt)를 만듭니다.)---",
r"---(library(dplyr)

apt <- data.frame(
  시군구 = c('경기도 용인수지구 상현동', '경기도 용인수지구 상현동',
             '경기도 용인수지구 풍덕천동', '경기도 수원시 영통동'),
  단지명 = c('상현상떼빌', '만현마을', '삼성래미안', '벽적골')
  )

# grepl: df$시군구 변수에서 용인수지구 단어가 있는 레코드를 솎아내기 ------  
  df%>%filter( grepl('용인수지구' , df$시군구))  
    
# grepl: 상현동 아파트들 중 상떼빌 아파트만 솎아내기 ------  
  df%>%filter( grepl('상현동', df$시군구) & grepl('상떼빌', df$단지명))    

# 기타: 문자 합치고 대체하고 속성변경 ------
  new_df$addr<-paste0(new_df$시군구, ' ', new_df$번지)  # 문자 합치기
  new_df$거래금액만원 <- gsub('\,', '', new_df$거래금액만원)  # 문자 대체
  new_df$거래금액만원 <- as.numeric(new_df$거래금액만원)  # 속성변경
)---"),

  page("group_by()와 summarize()",
r"---(group_by()로 그룹을 지정하고 summarize()로 그룹별 통계량을 계산합니다.
na.rm=T는 NA를 제외하며, n()은 그룹별 자료수입니다.
.groups = 'drop'는 그룹 지정을 해제한다는 뜻입니다.)---",
r"---(df %>% group_by(브랜드) %>%
  summarize(편의성평균=mean(conv, na.rm=T), 자료수=n(), .groups = 'drop')

## aggegate vs. group_by() summarize()  
   aggregate(가격만족도 ~ 브랜드, data = 데이터셋, FUN = mean)  
   데이터셋 %>% group_by(브랜드) %>% summarize(mean(가격만족도, na.rm=T))  
    
## 동일한 자료를 addr로 집계하고 동일한 대표 자료명은 첫 번째 자료명으로 설정
  
    df <- same_addr_apt %>% group_by(addr) %>%  
     summarize( 평균거래금액만원 = mean(거래금액만원, na.rm = TRUE),     
                건물명 = first(건물명),   # 그룹 내 동일한 값    
                addr = first(addr),   # 그룹 내 동일한 값  
                주택유형 = first(주택유형),   # 그룹 내 동일한 값   
                건축년도 = first(건축년도),  
                거래수 = n(),  
                long_x = first(long_x),  
                lat_y = first(lat_y),  
                .groups = 'drop' # 그룹 해제    
              )    
  )---"),

  page("recode() recode_values()",
r"---(recode()는 변수의 이전 값을 새 값으로 바꾼다
recode()는 '이전값 ~ 새값' 형식으로 값을 바꾼다
recode()는 파이프(%>%) 명령문을 사용하지 않는다. 변수는 'df$변수명'으로 지정한다

recode_values()는 '이전값 ~ 새값' 형식으로 숫자를 바꾼다
recode_values()도 파이프 명령문을 사용하지 않는다. 
dplyr 1.2.0 이상부터 포함된 명령문이다)---",

r"---(df$brand_se <- recode(df$브랜드, 'KIA' = '기아', 'HD' = '현대')

df$연령대 <- recode_values(df$연령대, 1~4, 2~3, 3~2, 4~1, 5~NA)

또는, df$연령대<-recoding(df, 연령대) # 입력값이 없으면 NA로, 새 값을 입력하면 새 값으로 변경

)---"),


  page("select(): 변수 선택",
r"---(select()는 필요한 변수(열)만 골라 새 데이터셋을 만듭니다.
지정한 순서대로 변수가 배열되며, -c(변수)를 지정하면 해당 변수를 제외합니다.)---",
r"---(NewDataset <- df %>% select(브랜드, 성별)
NewDataset

df %>% select(-c(v1)))---"),

  page("merge(): 데이터셋 병합",
r"---(merge()는 두 데이터셋을 공통 변수(by)를 기준으로 합칩니다.
세 개 이상은 파이프로 이어서 병합합니다. '%>%'는 반드시 앞 줄의 끝에 씁니다.
select()로 불필요한 변수를 뺀 뒤 병합할 수도 있습니다.)---",
r"---(data1 <- data.frame(id=1:3, v1=c(10, 20, 30))
data2 <- data.frame(id=1:3, v2=c('a', 'b', 'c'), v3=c(7, 8, 9))
data3 <- data.frame(id=1:3, v4=c(100, 200, 300))

NewDataset <- merge(data1, data2, by='id') %>%
  merge(data3, by='id')

NewDataset <- merge(data1, select(data2, -c(v3)), by='id') %>%
  merge(data3, by='id')
)---"),

  page("filter() & grepl()",
r"---(grepl('찾을 단어', 변수)는 단어가 포함되어 있으면 TRUE를 반환합니다.
filter()와 함께 사용해 apt의 시군구 변수에 '용인수지구'가 있는 레코드를 솎아냅니다.
filter명령문 사용시 & 는 '그리고', | 는 '또는'입니다.
)---",
r"---(

# 시군구에서 용인수지구 솎아내기
apt %>% filter( grepl('용인수지구', 시군구) )

#상현동 아파트들 중에서 상떼빌 아파트만 솎아내기
apt %>% filter( grepl('상현동', 시군구) & grepl('상떼빌', 단지명) )

)---"),


  page("arrange(): 정렬",
r"---(arrange()는 지정한 변수 순서대로 자료를 정렬합니다.
기본은 오름차순이며, desc()를 사용하면 내림차순입니다.
이 페이지에서는 정렬 예제에 사용할 df를 새로 만듭니다.)---",
r"---(df <- data.frame(
  브랜드 = c('KIA', 'HD', 'GM', 'KIA'),
  성별   = c('남', '여', '남', '여'),
  연령대 = c(20, 30, 40, 20),
  편의성 = c(4, 3, 2, 5)
  )

df <- df %>% arrange(연령대, 성별)
df
df <- df %>% arrange(desc(연령대), 성별, 브랜드)
df)---"),

  page("relocate(): 변수 위치 이동",
r"---(relocate()는 변수의 위치를 옮깁니다.
.before는 지정한 변수의 앞에, .after는 뒤에 배치합니다.)---",
r"---(df <- df %>% relocate(브랜드, .before=성별)
df
df <- df %>% relocate(브랜드, .after=성별)
df)---"),

  page("mutate(): 새 변수 만들기",
r"---(mutate()는 기존 변수를 이용해 새 변수를 만듭니다.
각 값에서 평균을 빼면 평균중심화(mean centering) 변수가 됩니다.
BasicData는 aj412s2 패키지의 내장 데이터입니다.)---",
r"---(library(aj412s2); library(dplyr)

df2 <- BasicData %>% mutate(gm.satprice = satprice-mean(satprice, na.rm=T),
                            gm.conv = conv-mean(conv, na.rm=T))
head(df2))---"),

  page("rename(): 변수명 변경",
r"---(rename()은 '새변수명 = 이전변수명' 형식으로 변수명을 바꿉니다.
colnames(df)[컬럼번호]에 새 이름을 지정하는 방법이 더 편리할 때도 있습니다.)---",
r"---(df <- rename(df, 새변수명=편의성)
df

colnames(df)[4] <- '편의성'    # 컬럼번호로 변경
df

또는, df<-renaming(df)

)---"),

  page("aggregate() vs group_by() + summarize()",
r"---(그룹별 평균은 R 기본 함수 aggregate()로도, dplyr로도 계산할 수 있습니다.
aggregate()의 formula는 '계산할 변수 ~ 그룹 변수'입니다.)---",
r"---(데이터셋 <- data.frame(
  브랜드     = c('KIA', 'HD', 'KIA', 'HD'),
  가격만족도 = c(4, 3, 5, 2)
  )

aggregate(가격만족도 ~ 브랜드, data = 데이터셋, FUN = mean)

데이터셋 %>% group_by(브랜드) %>% summarize(mean(가격만족도, na.rm=T)))---"),

  page("실거래가 자료: 주소와 거래금액 정리",
r"---(paste0()로 시군구와 번지를 결합해 주소(addr) 변수를 만듭니다.
쉼표가 있는 거래금액은 문자이므로, gsub()로 쉼표를 지운 뒤
as.numeric()으로 숫자로 바꿉니다. 아래 데이터는 가상의 예제입니다.)---",
r"---(library(dplyr)

df <- data.frame(
  시군구       = c('용인시 수지구 상현동', '용인시 수지구 상현동', '수원시 영통구 이의동'),
  번지         = c('100', '100', '200'),
  거래금액만원 = c('55,000', '57,000', '82,000'),
  건물명       = c('상떼빌', '상떼빌', '래미안'),
  주택유형     = c('아파트', '아파트', '아파트'),
  건축년도     = c(2005, 2005, 2012),
  long_x       = c(127.07, 127.07, 127.05),
  lat_y        = c(37.30, 37.30, 37.29)
  )

df$addr <- paste0(df$시군구, ' ', df$번지) # ' '은 blank를 만든다
df$거래금액만원 <- gsub(',', '', df$거래금액만원)
df$거래금액만원 <- as.numeric(df$거래금액만원)
df)---"),

  page("실거래가 자료: 주소별 요약",
r"---(addr별로 묶어 평균 거래금액과 거래수를 계산합니다.
first()는 그룹 안에서 값이 같은 변수의 첫 번째 값을 가져옵니다.
그룹 변수인 addr은 결과에 자동으로 포함되며, .groups='drop'은 그룹을 해제합니다.)---",
r"---(new_df2 <- new_df %>% group_by(addr) %>%
  summarize( 평균거래금액만원 = mean(거래금액만원, na.rm = TRUE),
             건물명 = first(건물명),     # 그룹 내 동일한 값
             주택유형 = first(주택유형), # 그룹 내 동일한 값
             건축년도 = first(건축년도),
             거래수 = n(),
             long_x = first(long_x),
             lat_y = first(lat_y),
             .groups = 'drop'            # 그룹 해제
           )
   
new_df2)---")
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
  tkwm.title(win, "e_dplyr : dplyr 명령문 (Ctrl+Enter 실행)")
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
