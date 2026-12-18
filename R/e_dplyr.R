# e_dplyr() : dplyr 명령문을 팝업창에서 한 주제씩 설명
#   Next ▶ : 다음 설명,  ◀ Prev : 이전 설명,  목록 : 원하는 주제로 이동
#   복사: '■ 설명' / '■ 명령문' 제목을 클릭하면 그 블록 전체가 선택됨 -> Ctrl+C
#         (드래그 선택, 우클릭 메뉴, '설명 복사'/'명령문 복사'/'본문 전체 복사' 버튼도 가능)
#   Alt+←/→ : 이전/다음 설명 (본문을 클릭한 뒤에는 ←/→ 가 본문 안에서의 이동에 쓰임)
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

  n <- length(pages)
  titles <- paste0(seq_len(n), ". ", vapply(pages, function(p) p$title, character(1)))
  current <- 1L

  win <- tcltk::tktoplevel()
  tcltk::tkwm.title(win, "e_dplyr : dplyr 명령문 설명")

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
