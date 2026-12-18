recoding<-function(name_dataset,  select_columns ) {

if (base::missing(name_dataset)) {
        cat("\033[1;32m# 명령문 예제 -------- \033[0m ", '\n')
		cat("\033[1;32m  df<-as.data.frame(df) \033[0m ", '\n')
		cat("\033[1;32m  미싱데이터로 표시하려면 NA 입력 \033[0m ", '\n')
        return( cat("\033[1;32m  df$변수명<-recoding(df, 변수명) \033[0m ", '\n') )
    }

cat("\033[1;31m## 문자 레코드를 숫자로 바꾸기 --------\033[0m ", '\n')

name_dataset<-as.data.frame(name_dataset)

##-----------------------------------
# 변수명을 컬럼 번호로 변경시키는 함수
##------------------------------------
find_col2<-function(DataSet, index_id ){
tmp_colnames<-colnames(DataSet)
n<-length(tmp_colnames)
for(i in 1:n){
  if(index_id==tmp_colnames[i]) {return(as.numeric(i))}
}
}

var_name <- deparse(substitute(select_columns))

select_columns<-find_col2(name_dataset, var_name)
##----------------------------------------


if(is.numeric(select_columns)==F) {select_columns<-find_col2(name_dataset, select_columns) }

##----------------------------------------


name_dataset<-as.data.frame(name_dataset)
tmpx<-name_dataset[ , select_columns]
k<-ncol(name_dataset)
n<-nrow(name_dataset)
origindata=c()
for(i in 1:n){
  origindata=c(origindata, tmpx[i])
}

tmp_unique<-sort(unique(origindata))
tmp_unique_count<-length(tmp_unique)
origindata2<-rep(NA, n)
cat( '  The variable is defined as :', class(origindata)  , '\n')
cat("  values in the '", colnames(name_dataset)[select_columns], "' are : ",'\n')
cat('  ----------------------', '\n')
cat("  "); print(tmp_unique)
cat('  ----------------------', '\n')
cat(' ', '\n')

if( class(origindata)=="character") {
  for(j_count in 1:tmp_unique_count){
    input_number<-readline(paste0("Origin: ", tmp_unique[j_count], " -> Change the origin into : "))
    origindata2[origindata==tmp_unique[j_count]]<-input_number
  }  }


if( class(origindata)=="numeric" | class(origindata)=="integer" ) {
  for(j_count in 1:tmp_unique_count){
    input_number<-readline(paste0("Origin: ", tmp_unique[j_count], " -> Change the origin into : "))
    origindata2[origindata==tmp_unique[j_count]]<-input_number
  }  }

  # 입력값 "NA"나 빈 입력은 미싱데이터로, 모두 숫자이면 숫자 벡터로 반환 (df$conv <- recoding(df, conv))
  origindata2[origindata2 %in% c("NA", "")] <- NA
  num <- suppressWarnings(as.numeric(origindata2))
  if (all(is.na(num) == is.na(origindata2))) num else origindata2
}
