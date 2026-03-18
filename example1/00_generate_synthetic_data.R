## =============================================================================
## 00_generate_synthetic_data.R
## 코로나19 정신건강 패널조사 가상 데이터 생성
## - 최종보고서(2022)의 실제 분포를 참고하여 현실적인 가상 데이터 생성
## - 패널 구조: 3,893명 x 4 waves (2022~2025), 탈락률 반영
## =============================================================================

library(data.table)
library(MASS)  # mvrnorm for correlated variables

set.seed(2026)

# === 패널 설계 ===
n_general   <- 1963L   # 일반국민 패널 (보고서 기준)
n_confirmed <- 640L    # 확진경험자 패널
# 2차 이후 확진경험자 확대: 보고서 권고에 따라 wave2부터 1,290명으로 확대
n_conf_extra <- 650L   # wave2부터 추가
n_total_w1  <- n_general + n_confirmed  # 2,603 (1차)
n_waves     <- 4L      # 2022~2025

cat("=== 가상 데이터 생성 시작 ===\n")
cat(sprintf("일반국민: %d, 확진경험자(1차): %d, 총 1차: %d\n",
            n_general, n_confirmed, n_total_w1))

# =============================================================================
# 1. 개인별 불변 속성 생성 (time-invariant)
# =============================================================================

persons <- data.table(
  panel_id   = sprintf("P%05d", 1:(n_total_w1 + n_conf_extra)),
  panel_type = c(rep(1L, n_general), rep(2L, n_confirmed), rep(2L, n_conf_extra)),
  wave1 = c(rep(TRUE, n_total_w1), rep(FALSE, n_conf_extra))
)
n_all <- nrow(persons)

# 성별 (보고서: 일반 남49.5%, 확진 남50.4%)
persons[panel_type == 1, sex := sample(1:2, .N, replace = TRUE, prob = c(0.495, 0.505))]
persons[panel_type == 2, sex := sample(1:2, .N, replace = TRUE, prob = c(0.504, 0.496))]

# 연령 (15~79세, 보고서 연령분포 참고)
age_grp <- list(15:19, 20:29, 30:39, 40:49, 50:59, 60:79)
age_p_gen  <- c(0.054, 0.119, 0.131, 0.171, 0.190, 0.335)
age_p_conf <- c(0.039, 0.167, 0.153, 0.168, 0.200, 0.273)
persons[panel_type == 1, age_w1 := {
  g <- sample(1:6, .N, replace = TRUE, prob = age_p_gen)
  sapply(g, function(i) sample(age_grp[[i]], 1))
}]
persons[panel_type == 2, age_w1 := {
  g <- sample(1:6, .N, replace = TRUE, prob = age_p_conf)
  sapply(g, function(i) sample(age_grp[[i]], 1))
}]

# 권역 (1=서울/인천/경기/강원, 2=부산/울산/경남, 3=대구/경북, 4=대전/충청/세종, 5=광주/전라/제주)
reg_p_gen  <- c(0.503, 0.148, 0.098, 0.131, 0.120)
reg_p_conf <- c(0.683, 0.094, 0.102, 0.068, 0.054)
persons[panel_type == 1, region := sample(1:5, .N, replace = TRUE, prob = reg_p_gen)]
persons[panel_type == 2, region := sample(1:5, .N, replace = TRUE, prob = reg_p_conf)]

# 학력 (1=중졸이하, 2=고졸, 3=대졸이상)
edu_p_gen  <- c(0.139, 0.325, 0.536)
edu_p_conf <- c(0.127, 0.463, 0.410)
persons[panel_type == 1, edu := sample(1:3, .N, replace = TRUE, prob = edu_p_gen)]
persons[panel_type == 2, edu := sample(1:3, .N, replace = TRUE, prob = edu_p_conf)]

# 혼인상태 (1=미혼, 2=기혼/사실혼, 3=별거/사별/이혼)
mar_p_gen  <- c(0.278, 0.601, 0.121)
mar_p_conf <- c(0.322, 0.540, 0.138)
persons[panel_type == 1, marital := sample(1:3, .N, replace = TRUE, prob = mar_p_gen)]
persons[panel_type == 2, marital := sample(1:3, .N, replace = TRUE, prob = mar_p_conf)]

# 세대유형 (1=1세대, 2=2세대, 3=3세대이상)
persons[panel_type == 1, household_type := sample(1:3, .N, replace = TRUE, prob = c(0.294, 0.642, 0.065))]
persons[panel_type == 2, household_type := sample(1:3, .N, replace = TRUE, prob = c(0.300, 0.630, 0.070))]

# 주택유형 (1=단독, 2=아파트, 3=연립다세대, 4=기타)
persons[panel_type == 1, housing_type := sample(1:4, .N, replace = TRUE, prob = c(0.295, 0.492, 0.208, 0.005))]
persons[panel_type == 2, housing_type := sample(1:4, .N, replace = TRUE, prob = c(0.280, 0.500, 0.215, 0.005))]

# 기초생활수급 (1=예, 2=과거수급, 3=아니오)
persons[, basic_livelihood := sample(1:3, .N, replace = TRUE, prob = c(0.018, 0.009, 0.973))]

# 다문화가정 (0=아니오, 1=예)
persons[, multicultural := sample(0:1, .N, replace = TRUE, prob = c(0.981, 0.019))]

# 확진경험자 전용: 확진시기, 중증도
persons[panel_type == 2 & wave1 == TRUE,
        covid_timing := sample(1:3, .N, replace = TRUE, prob = c(0.138, 0.390, 0.472))]
persons[panel_type == 2 & wave1 == FALSE,
        covid_timing := sample(2:3, .N, replace = TRUE, prob = c(0.4, 0.6))]
persons[panel_type == 2, covid_severity := sample(1:4, .N, replace = TRUE, prob = c(0.311, 0.634, 0.040, 0.016))]
persons[panel_type == 2, quarantine_days := pmax(7, round(rnorm(.N, 14.7, 3.5)))]

cat(sprintf("개인 속성 생성 완료: %d명\n", n_all))

# =============================================================================
# 2. Wave별 종단 데이터 생성 (time-varying)
# =============================================================================

wave_list <- list()
for (w in 1:n_waves) {
  if (w == 1) {
    ids <- persons[wave1 == TRUE, panel_id]
  } else {
    prev_ids <- wave_list[[w - 1]]$panel_id
    retain <- sample(c(TRUE, FALSE), length(prev_ids), replace = TRUE,
                     prob = c(0.92, 0.08))
    ids <- prev_ids[retain]
    if (w == 2) ids <- c(ids, persons[wave1 == FALSE, panel_id])
  }
  wave_list[[w]] <- data.table(panel_id = ids, wave = w)
}

panel_long <- rbindlist(wave_list)
panel_long <- merge(panel_long, persons, by = "panel_id", all.x = TRUE)

# 연령: wave1 기준 + (wave - 1)
panel_long[, age := age_w1 + (wave - 1L)]
panel_long[, age_w1 := NULL]
panel_long[, wave1 := NULL]

cat(sprintf("종단 구조 생성: %d행 (%d명 x %d waves, 탈락 반영)\n",
            nrow(panel_long), uniqueN(panel_long$panel_id), n_waves))

# =============================================================================
# 3. 시변 변수 생성 (가변 속성)
# =============================================================================

N <- nrow(panel_long)

# --- 취업/직업 ---
panel_long[, employ := sample(1:2, N, replace = TRUE, prob = c(0.655, 0.345))]
occ_p <- c(0.031, 0.111, 0.229, 0.131, 0.130, 0.026, 0.066, 0.071, 0.088)
occ_p <- occ_p / sum(occ_p)
panel_long[employ == 1, occupation := sample(1:9, .N, replace = TRUE, prob = occ_p)]
panel_long[employ == 2, occupation := NA_integer_]
panel_long[employ == 1, employ_type := sample(1:3, .N, replace = TRUE, prob = c(0.725, 0.263, 0.013))]

# 월가구소득 (1=150만미만, 2=150~300만, 3=300~500만, 4=500만이상)
panel_long[, monthly_income := sample(1:4, N, replace = TRUE, prob = c(0.111, 0.203, 0.348, 0.338))]
panel_long[, income_change := sample(1:3, N, replace = TRUE, prob = c(0.35, 0.55, 0.10))]
panel_long[, consumption_change := sample(1:3, N, replace = TRUE, prob = c(0.40, 0.50, 0.10))]

# --- 스트레스 ---
panel_long[, stress_daily := sample(1:4, N, replace = TRUE, prob = c(0.25, 0.55, 0.15, 0.05))]
panel_long[, stress_covid := sample(1:4, N, replace = TRUE, prob = c(0.20, 0.50, 0.22, 0.08))]

# --- Likert 문항 생성 함수 (잠재변수 기반, 문항간 상관 반영) ---
gen_likert_items <- function(n, n_items, mean_total, sd_total, max_per_item) {
  latent <- rnorm(n, mean_total / n_items, sd_total / n_items)
  items <- matrix(NA_integer_, nrow = n, ncol = n_items)
  for (j in 1:n_items) {
    noise <- rnorm(n, 0, 0.5)
    raw <- latent + noise
    items[, j] <- pmin(pmax(round(raw), 0L), max_per_item)
  }
  items
}

# --- GAD-7 (불안): 7문항, 각 0~3, 총 0~21 ---
gad7 <- gen_likert_items(N, 7, mean_total = 2.4, sd_total = 3.5, max_per_item = 3L)
for (j in 1:7) panel_long[, paste0("gad7_", j) := gad7[, j]]
panel_long[, gad7_total := gad7_1 + gad7_2 + gad7_3 + gad7_4 + gad7_5 + gad7_6 + gad7_7]
panel_long[panel_type == 2, gad7_total := pmin(21L, gad7_total + sample(0:2, .N, replace = TRUE, prob = c(0.5, 0.35, 0.15)))]

# --- PHQ-9 (우울): 9문항, 각 0~3, 총 0~27 ---
phq9 <- gen_likert_items(N, 9, mean_total = 2.7, sd_total = 4.0, max_per_item = 3L)
for (j in 1:9) panel_long[, paste0("phq9_", j) := phq9[, j]]
panel_long[, phq9_total := phq9_1 + phq9_2 + phq9_3 + phq9_4 + phq9_5 +
             phq9_6 + phq9_7 + phq9_8 + phq9_9]
panel_long[panel_type == 2, phq9_total := pmin(27L, phq9_total + sample(0:2, .N, replace = TRUE, prob = c(0.45, 0.35, 0.20)))]

# --- PSQI-K (수면): C1~C7, 각 0~3, 총 0~21 ---
psqi <- gen_likert_items(N, 7, mean_total = 4.1, sd_total = 2.8, max_per_item = 3L)
for (j in 1:7) panel_long[, paste0("psqi_c", j) := psqi[, j]]
panel_long[, psqi_total := psqi_c1 + psqi_c2 + psqi_c3 + psqi_c4 + psqi_c5 + psqi_c6 + psqi_c7]

# 수면시간
panel_long[, sleep_hours := round(pmin(12, pmax(3, rnorm(N, 6.8, 1.2))), 1)]

# --- K-CFQ (만성피로): 11문항, 각 0~3, 총 0~33 ---
cfq <- gen_likert_items(N, 11, mean_total = 11.5, sd_total = 5.5, max_per_item = 3L)
for (j in 1:11) panel_long[, paste0("cfq_", j) := cfq[, j]]
panel_long[, cfq_total := cfq_1 + cfq_2 + cfq_3 + cfq_4 + cfq_5 + cfq_6 +
             cfq_7 + cfq_8 + cfq_9 + cfq_10 + cfq_11]

# --- 건강 만족도 (0~10) ---
panel_long[, health_sat_usual := sample(0:10, N, replace = TRUE,
                                        prob = dnorm(0:10, 5.2, 2.0) / sum(dnorm(0:10, 5.2, 2.0)))]
panel_long[, health_sat_covid := pmax(0L, health_sat_usual + sample(-2:1, N, replace = TRUE, prob = c(0.15, 0.35, 0.35, 0.15)))]

# --- 자살 관련 (이항) ---
panel_long[, suicide_ideation := rbinom(N, 1, 0.025)]
panel_long[, suicide_plan    := rbinom(N, 1, 0.012)]
panel_long[, suicide_attempt := rbinom(N, 1, 0.008)]
panel_long[, selfharm        := rbinom(N, 1, 0.010)]
panel_long[panel_type == 2, suicide_ideation := rbinom(.N, 1, 0.035)]

# --- 정신건강 서비스 ---
panel_long[, mh_counseling := rbinom(N, 1, 0.032)]

# --- 흡연 ---
panel_long[, smoke_ever := rbinom(N, 1, 0.35)]
panel_long[smoke_ever == 1, smoke_days := sample(1:4, .N, replace = TRUE, prob = c(0.30, 0.10, 0.10, 0.50))]
panel_long[smoke_ever == 1, smoke_amount := pmax(1, round(rnorm(.N, 12, 5)))]
panel_long[smoke_ever == 1, smoke_change := sample(1:4, .N, replace = TRUE, prob = c(0.15, 0.25, 0.50, 0.10))]

# --- 음주 ---
panel_long[, drink_ever := rbinom(N, 1, 0.75)]
panel_long[drink_ever == 1, drink_freq := sample(0:4, .N, replace = TRUE, prob = c(0.10, 0.30, 0.30, 0.20, 0.10))]
panel_long[drink_ever == 1, drink_amount := sample(0:4, .N, replace = TRUE, prob = c(0.25, 0.30, 0.25, 0.12, 0.08))]
panel_long[drink_ever == 1, drink_binge := sample(0:4, .N, replace = TRUE, prob = c(0.40, 0.25, 0.20, 0.10, 0.05))]
panel_long[drink_ever == 1, drink_change := sample(1:4, .N, replace = TRUE, prob = c(0.18, 0.22, 0.50, 0.10))]

# --- 방역주체 신뢰 (1~4) ---
panel_long[, trust_govt    := sample(1:4, N, replace = TRUE, prob = c(0.05, 0.25, 0.50, 0.20))]
panel_long[, trust_medical := sample(1:4, N, replace = TRUE, prob = c(0.03, 0.15, 0.52, 0.30))]
panel_long[, trust_media   := sample(1:4, N, replace = TRUE, prob = c(0.10, 0.35, 0.42, 0.13))]
panel_long[, trust_expert  := sample(1:4, N, replace = TRUE, prob = c(0.04, 0.18, 0.50, 0.28))]

# --- 사회적지지 ---
panel_long[, support_count := sample(1:4, N, replace = TRUE, prob = c(0.05, 0.30, 0.35, 0.30))]
panel_long[, close_count   := sample(1:4, N, replace = TRUE, prob = c(0.03, 0.25, 0.40, 0.32))]
panel_long[, contact_freq  := sample(1:4, N, replace = TRUE, prob = c(0.05, 0.20, 0.40, 0.35))]

# 외로움 척도 (6문항, 각 0~3, 총 0~18)
lone <- gen_likert_items(N, 6, mean_total = 4.5, sd_total = 3.0, max_per_item = 3L)
for (j in 1:6) panel_long[, paste0("loneliness_", j) := lone[, j]]
panel_long[, loneliness_total := loneliness_1 + loneliness_2 + loneliness_3 +
             loneliness_4 + loneliness_5 + loneliness_6]

# --- 낙인 ---
panel_long[panel_type == 1, paste0("stigma_g", 1:6) := lapply(1:6, function(j) {
  sample(1:5, .N, replace = TRUE, prob = c(0.05, 0.15, 0.30, 0.35, 0.15))
})]
panel_long[panel_type == 2, paste0("stigma_c", 1:8) := lapply(1:8, function(j) {
  sample(1:4, .N, replace = TRUE, prob = c(0.15, 0.35, 0.35, 0.15))
})]

# --- 외상후 성장 PTGI (총점 0~80) ---
panel_long[, ptgi_total := pmax(0, pmin(80, round(rnorm(N, 40, 15))))]

# --- 만성질환 (상위 7개, 0/1) ---
panel_long[, chronic_hypertension  := rbinom(N, 1, 0.169)]
panel_long[, chronic_diabetes      := rbinom(N, 1, 0.074)]
panel_long[, chronic_dyslipidemia  := rbinom(N, 1, 0.073)]
panel_long[, chronic_rhinitis      := rbinom(N, 1, 0.024)]
panel_long[, chronic_arthritis     := rbinom(N, 1, 0.022)]
panel_long[, chronic_osteoporosis  := rbinom(N, 1, 0.013)]
panel_long[, chronic_thyroid       := rbinom(N, 1, 0.013)]

# --- 예방접종 ---
panel_long[, vaccinated := rbinom(N, 1, 0.87)]
panel_long[vaccinated == 1, vaccine_type := sample(1:4, .N, replace = TRUE, prob = c(0.40, 0.25, 0.25, 0.10))]

# =============================================================================
# 4. 정리 및 저장
# =============================================================================

setorder(panel_long, panel_id, wave)

cat(sprintf("\n=== 최종 데이터 ===\n"))
cat(sprintf("총 행 수: %d\n", nrow(panel_long)))
cat(sprintf("총 인원: %d\n", uniqueN(panel_long$panel_id)))
cat(sprintf("변수 수: %d\n", ncol(panel_long)))
cat(sprintf("Wave별 인원:\n"))
print(panel_long[, .(n = uniqueN(panel_id)), by = wave])
cat(sprintf("패널유형별:\n"))
print(panel_long[, .(n = uniqueN(panel_id)), by = .(panel_type)])

fwrite(panel_long, "synthetic_panel_data.csv")
cat("\n>> synthetic_panel_data.csv 저장 완료\n")
