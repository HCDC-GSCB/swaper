library(readxl)
library(tidyverse)
library(surveillance)
library(googlesheets4)
library(googledrive)
library(patchwork)
library(sf)
library(gt)
library(DT)
library(htmltools)
library(rmapshaper)
library(purrr)

## Load data GG Drive
load_data <- function(url, sheet) {
  gs4_deauth()
  df <- read_sheet(url, sheet = sheet)
  return(df)
}

# 1. Hàm lấy danh sách năm tham chiếu (CỐ ĐỊNH)
get_fixed_ref_years <- function(disease_name) {
  if (disease_name == "Sốt xuất huyết") {
    return(c(2016, 2017, 2020, 2023, 2024))
  } else {
    return(c(2017, 2019, 2020, 2022, 2024))
  }
}

# Helper làm sạch giá trị bất thường (Inf/NaN -> NA) để tránh lỗi khi xuất JSON/.dat
clean_upperbound <- function(vec, n_len) {
  if (is.null(vec) || length(vec) == 0) return(rep(NA_real_, n_len))
  vec <- as.numeric(vec)
  vec[!is.finite(vec)] <- NA_real_
  return(vec)
}

calculate_all_thresholds <- function(df, ref_years, target_year) {
  
  # --- 1. KIỂM TRA DỮ LIỆU ĐẦU VÀO ---
  df_ref <- df %>% filter(year %in% ref_years)
  df_target <- df %>% filter(year == target_year)
  
  if (nrow(df_target) == 0) return(NULL)
  
  max_week_current <- suppressWarnings(max(df_target$week, na.rm = TRUE))
  if (is.infinite(max_week_current)) return(NULL)
  
  # --- 2. CHUẨN BỊ DỮ LIỆU ---
  df_final_input <- bind_rows(df_ref, df_target) %>%
    arrange(year, week)
  
  observed_cases <- df_final_input$cases
  if (length(observed_cases) < 52) return(NULL)
  
  # --- 3. CẤU HÌNH THUẬT TOÁN ---
  stsObj <- sts(observed = observed_cases, start = c(2020, 1), frequency = 52)
  disProgObj <- sts2disProg(stsObj)
  
  start_idx <- 261 # Bắt đầu từ năm thứ 6 (sau 5 năm tham chiếu)
  end_idx <- 260 + max_week_current
  
  if (start_idx > length(disProgObj$observed)) return(NULL)
  end_idx <- min(end_idx, length(disProgObj$observed))
  
  control_range <- start_idx:end_idx
  n_range <- length(control_range)
  
  # --- 4. CHẠY CÁC THUẬT TOÁN ĐANG PHÁT TRIỂN (TRYCATCH RIÊNG TỪNG THUẬT TOÁN) ---
  
  # 4.1 Farrington
  far_vals <- tryCatch({
    res <- algo.farrington(
      disProgObj,
      control = list(range = control_range, b = 5, w = 1, reweight = TRUE, verbose = FALSE)
    )
    clean_upperbound(res$upperbound, n_range)
  }, error = function(e) rep(NA_real_, n_range))
  
  # 4.2 CUSUM
  cus_vals <- tryCatch({
    res <- algo.cusum(
      disProgObj,
      control = list(range = control_range, k = 1.04, h = 2.26, trans = "rossi")
    )
    clean_upperbound(res$upperbound, n_range)
  }, error = function(e) rep(NA_real_, n_range))
  
  # 4.3 Bayesian (Bayes1 trong surveillance: b = 0, w = 6, actY = TRUE, alpha = 0.05)
  bayes_vals <- tryCatch({
    res <- algo.bayes1(
      disProgObj,
      control = list(range = control_range, alpha = 0.05)
    )
    clean_upperbound(res$upperbound, n_range)
  }, error = function(e) rep(NA_real_, n_range))
  
  # 4.4 RKI (mặc định RKI3: b = 2, w = 4, actY = FALSE; sửa b/w nếu muốn đổi biến thể RKI1/RKI2)
  rki_vals <- tryCatch({
    res <- algo.rki(
      disProgObj,
      control = list(range = control_range, b = 2, w = 4, actY = FALSE)
    )
    clean_upperbound(res$upperbound, n_range)
  }, error = function(e) rep(NA_real_, n_range))
  
  # --- 5. TÍNH SEASONAL & NGƯỠNG THEO LUẬT PHÒNG BỆNH (MEAN + 1SD, MEAN + 2SD) ---
  grand_median <- median(df_ref$cases, na.rm = TRUE)
  stats_ref <- df_ref %>%
    group_by(week) %>%
    summarise(
      Seasonal = grand_median,
      mean_val = mean(cases, na.rm = TRUE),
      sd_val = sd(cases, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      Mean_1SD = pmax(0, mean_val + 1 * sd_val),
      CDC      = pmax(0, mean_val + 2 * sd_val) # Mean + 2SD (giữ tên CDC để tương thích backend.R)
    ) %>%
    select(week, Seasonal, Mean_1SD, CDC)
  
  # --- 6. TỔNG HỢP KẾT QUẢ ---
  result_df <- data.frame(
    Year       = target_year,
    Week       = 1:52,
    Farrington = NA_real_,
    Cusum      = NA_real_,
    Bayesian   = NA_real_,
    RKI        = NA_real_
  )
  
  if (n_range > 0) {
    result_df$Farrington[1:n_range] <- far_vals
    result_df$Cusum[1:n_range]      <- cus_vals
    result_df$Bayesian[1:n_range]   <- bayes_vals
    result_df$RKI[1:n_range]        <- rki_vals
  }
  
  result_df <- result_df %>%
    left_join(stats_ref, by = c("Week" = "week"))
  
  if ("cases" %in% names(df_target)) {
    result_df <- result_df %>%
      left_join(df_target %>% select(week, cases), by = c("Week" = "week"))
  }
  
  # Cắt dữ liệu các tuần tương lai
  result_df$Seasonal[result_df$Week > max_week_current] <- NA_real_
  result_df$Mean_1SD[result_df$Week > max_week_current] <- NA_real_
  result_df$CDC[result_df$Week > max_week_current]      <- NA_real_
  
  return(result_df)
}

process_unit_multi_years <- function(df_unit, unit_name, disease_name, target_years) {
  all_years_res <- list()
  fixed_refs <- get_fixed_ref_years(disease_name)
  
  for (yr in target_years) {
    res <- calculate_all_thresholds(df_unit, fixed_refs, target_year = yr)
    
    if (!is.null(res)) {
      res$Disease <- disease_name
      res$WardId  <- unit_name
      all_years_res[[as.character(yr)]] <- res
    }
  }
  
  if (length(all_years_res) > 0) {
    return(bind_rows(all_years_res))
  } else {
    return(NULL)
  }
}