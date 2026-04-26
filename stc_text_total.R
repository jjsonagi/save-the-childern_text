

rm(list=ls())

library('multilinguer')
library('tidyverse')
library('haven')
library('psych')
library('reshape')
library('readxl')
library('writexl')
library('dplyr')
library('stringr')
library('tidytext')
library('KoNLP')
library('wordcloud')
library('RColorBrewer')
library('RcppMeCab')
library('bitNLP') # 형태소 분석기 소개 https://r2bit.com/bitNLP/

setwd("G:/내 드라이브/jonghwa/data/2026_세이브더칠드런/텍스트자료")




library(readr)
#write_excel_csv(stopword, "stopword.csv")
#stopword <- read_csv("stopword.csv")


#####################################네트워크 분석###########################################
# 파일 불러오기
text_data = read_xlsx("text_data_2026_stc.xlsx")
head(text_data)

# 1. 세 변수를 합쳐서 t_eval 생성
report_proj <- text_data %>%
  mutate(t_eval = paste(coalesce(e_contents, ""), 
                        coalesce(w_eval, ""), 
                        coalesce(c_resp, ""), 
                        sep = " ")) %>%
  # 앞뒤 및 연속된 불필요한 공백 정리
  mutate(t_eval = str_squish(t_eval))

# 2. 결과 확인
head(report_proj$t_eval)

a <- report_proj %>%
  count(org)


### 전처리

# 분석 그룹구분(전체)

report_proj_nt <- report_proj  %>%
  select(c_mixed,t_eval) %>%
  mutate(id=row_number())

print(report_proj_nt)

write_xlsx(report_proj_nt,path = "report_proj_nt.xlsx")

report_proj_nt <- report_proj_nt %>%
  mutate(t_eval = str_replace_all(t_eval,"[^가-힣]"," "),
         t_eval = str_squish(t_eval))


head(report_proj_nt)


## 토큰화
# 1. '단어/품사' 형태를 만드는 토크나이저 함수 정의
# (res는 리스트이므로 lapply를 사용하여 품사 태그를 붙여줍니다)
mecab_tokenizer <- function(text) {
  res <- morpho_mecab(text, type = "morpheme") #
  
  lapply(res, function(x) {
    if(length(x) == 0) return(character(0))
    paste0(x, "/", names(x)) #
  })
}

# 2. 토큰화 실행 
report_proj_tk_sim <- report_proj_nt %>%
  # 데이터에 실제 존재하는 열 이름인 't_eval'를 사용해야 합니다.
  filter(!is.na(t_eval)) %>% 
  # 토큰화 수행
  unnest_tokens(output = pre_word, 
                input = t_eval,    # 여기를 proj에서 w_eval로 수정했습니다!
                token = mecab_tokenizer) %>% 
  group_by(id) %>%
  mutate(word_order = 1:n()) %>%
  ungroup()


# warnings()

n_done <- report_proj_tk_sim %>% 
  filter(str_detect(pre_word, "/nng|/nnp|/nnb|/nr|/np")) %>% # 체언만 찾기
  mutate(word = str_remove(pre_word, "/.*$"))

p_done <- report_proj_tk_sim %>% 
  filter(str_detect(pre_word, "/vv|/va")) %>% # 용언만 찾기
  filter(!str_detect(pre_word, "ep|ef|ec|etn|et")) %>%
  mutate(word = str_replace_all(pre_word, "/.*$","다"))

report_proj_tk <- bind_rows(n_done,p_done) %>% # 체언 데이터와 용언 데이터 합치기
  arrange(desc(id)) %>%
  filter(str_count(word)>1) %>% # 글자수 1개 초과만 포함
  select(-pre_word) %>%
  arrange(id)

# 불용어 목록 만들기
stopword <- tibble(word=c("하다", "있다", "이다", "했다", "않다", "함다", "인다", "대해다", "할다", "해다", "되다",
                          "줌다", "했으나다", "대부분", "보였으며다", "한다다", 
                          "아동", "참여", "수업", "차시", "회기", 
                          "서준", "우정식", "지호", "하람", "유나", "박서준", "박시", "우태호", "정명훈", "조현아", 
                          "지아", "남궁해", "박건우", "선호", "송채", "엄준", "이태양", "장지연", "정민지", "지서연", 
                          "김신우", "김윤희", "민정", "박은주", "이가윤", "이단비", "이시윤")
)


report_proj_tk_nt <- report_proj_tk %>%
  mutate(word = str_replace_all(word, ".*중도입국청소년.*", "중도입국청소년"),
         word = str_replace_all(word, ".*북한이탈.*", "북한이탈주민"),
         word = str_replace_all(word, ".*아이.*", "아동"),
         word = str_replace_all(word, ".*어린이.*", "아동"),
         word = str_replace_all(word, ".*아동.*", "아동"),
         word = str_replace_all(word, ".*청소년.*", "청소년"),
         word = str_replace_all(word, ".*어머니.*", "부모"),
         word = str_replace_all(word, ".*엄마.*", "부모"),
         word = str_replace_all(word, ".*신정.*", "복지관"),
         word = str_replace_all(word, ".*보호자.*", "부모"),
         word = str_replace_all(word, ".*부모.*", "부모"),
         word = str_replace_all(word, ".*가족.*", "가족"),
         word = str_replace_all(word, ".*지역.*", "지역사회"),
         word = str_replace_all(word, ".*친구.*", "친구"),
         word = str_replace_all(word, ".*담당.*", "담당자"),
         word = str_replace_all(word, ".*당당.*", "당당한"),
         word = str_replace_all(word, ".*대인관계.*", "인간관계"),
         word = str_replace_all(word, ".*자존.*", "자아존중감"),
         word = str_replace_all(word, ".*이곳.*", "지역사회"),
         word = str_replace_all(word, ".*남한.*", "한국사회"),
         word = str_replace_all(word, ".*재미.*", "재미있는"),
         word = str_replace_all(word, ".*지속.*", "지속적인"),
         word = str_replace_all(word, ".*아들.*", "자녀"),
         word = str_replace_all(word, ".*딸.*", "자녀"),
         word = str_replace_all(word, ".*자식.*", "자녀"),
         word = str_replace_all(word, ".*자녀들.*", "자녀"),
         word = str_replace_all(word, ".*얘기.*", "대화"),
         word = str_replace_all(word, ".*느린학습자.*", "느린학습자"),
         word = str_replace_all(word, ".*지속적.*", "지속적인"),
         word = str_replace_all(word, ".*가능.*", "가능한"),
         word = str_replace_all(word, ".*활동.*", "활동"),
         word = str_replace_all(word, ".*장애인.*", "장애인"),
         word = str_replace_all(word, ".*초등학생.*", "아동"),
         word = str_replace_all(word, ".*중학생.*", "청소년"),
         word = str_replace_all(word, ".*고등학생.*", "청소년"),
         word = str_replace_all(word, ".*학생들.*", "학생"),
         word = str_replace_all(word, ".*확인.*", "확인"),
         word = str_replace_all(word, ".*주민.*", "주민"),
         word = str_replace_all(word, ".*멘토.*", "멘토링"),
         word = str_replace_all(word, ".*가정.*", "가정"),
         word = str_replace_all(word, ".*가족.*", "가정"),
         word = str_replace_all(word, ".*초등학교.*", "학교"),
         word = str_replace_all(word, ".*중학교.*", "학교"),
         word = str_replace_all(word, ".*고등학교.*", "학교"),
         word = str_replace_all(word, ".*한글스쿨.*", "한글스쿨"),
         word = str_replace_all(word, ".*선생님.*", "선생"),
         word = str_replace_all(word, ".*교사사.*", "선생"),
         word = str_replace_all(word, ".*강사.*", "선생"),
         word = str_replace_all(word, ".*한국어.*", "한국말"),
         word = str_replace_all(word, ".*한글.*", "한국말"),
         word = str_replace_all(word, ".*대학생들.*", "봉사자"),
         word = str_replace_all(word, ".*봉사.*", "봉사자"),
         word = str_replace_all(word, ".*대학.*", "대학진학"),
         word = str_replace_all(word, ".*진학.*", "대학진학"),
         word = str_replace_all(word, ".*학습.*", "학습"),
         word = str_replace_all(word, ".*두리하나마을.*", "두리하나마을"),
         word = str_replace_all(word, ".*실행.*", "실행"),
         word = str_replace_all(word, ".*참여.*", "참여"),
         word = str_replace_all(word, ".*장래.*", "장래희망"),
         word = str_replace_all(word, ".*비전.*", "장래희망"),
         word = str_replace_all(word, ".*휴대폰.*", "스마트폰"),
         word = str_replace_all(word, ".*핸드폰.*", "스마트폰"),
         word = str_replace_all(word, ".*경계선.*", "경계선지능"),
         word = str_replace_all(word, ".*지능.*", "경계선지능"),
         word = str_replace_all(word, ".*청년.*", "청년"),
         word = str_replace_all(word, ".*우울.*", "우울"),
         word = str_replace_all(word, ".*상향.*", "증진")
  ) %>%
  mutate(word = if_else(word == "사회", "지역사회", word)) %>%
  filter(!word %in% stopword$word)

filtered_data <- report_proj_tk_nt %>%
  filter(str_detect(word, "학습"))


write_xlsx(report_proj_tk_nt,path = "report_proj_tk_nt.xlsx")



## 단어 동시 출현 빈도 구하기
library(widyr)

pair <- report_proj_tk_nt %>%
  add_count(word) %>%
  filter(n>=30) %>%
  pairwise_count(item = word,
                 feature = id,
                 sort = TRUE)


## 네트워크 그래프 만들기
library(tidygraph)

set.seed(1234)
graph_cors <- pair %>%
  filter(n >= 40) %>%
  as_tbl_graph(directed =F) %>%
  mutate(centrality=centrality_degree(),
         group=as.factor(group_infomap()))


library(ggraph)

set.seed(1234)
ggraph(graph_cors, layout = "fr")+
  geom_edge_link(color = "gray50",  
                 alpha = 0.5)+
  scale_edge_width(range = c(1,1.8))+ # 엣지두께범위
  geom_node_point(aes(size=centrality,
                      color=group),
                  show.legend=F)+
  scale_size(range=c(3,15))+
  geom_node_text(aes(label=name),
                 repel = T,
                 size = 5,
                 family = "nanumgothic")+
  theme_graph()


