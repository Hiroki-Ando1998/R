setwd("C:/CDC_WastewaterSurveillance")

library(dplyr)
library(ggplot2)
library(cowplot)
library(readr)
library(INLA)

# 1. データ読み込みと時点インデックス作成
df_s_2 <- read.csv("df_IAV_site_145.csv")
df_s_2$date <- as.Date(df_s_2$date)

n_all <- nrow(df_s_2)
idx_start <- which(df_s_2$date == as.Date("2024-11-26"))
idx_b <- idx_start - 1
idx_a <- n_all - idx_b

# 各観測系列のベクトル作成（元コードの条件に準拠）
y_ww_scan_b <- ifelse(seq_len(n_all) < idx_start & df_s_2$positive_scan >= 1,
                      log10(df_s_2$ww_obs_scan), NA_real_)
y_ww_scan_a <- ifelse(seq_len(n_all) >= idx_start & df_s_2$positive_scan >= 1,
                      log10(df_s_2$ww_obs_scan), NA_real_)
y_ww_state  <- ifelse(df_s_2$positive_state >= 1,
                      log10(df_s_2$ww_obs_state), NA_real_)

z_nd_scan_b <- ifelse(seq_len(n_all) < idx_start & df_s_2$positive_scan >= 0,
                      df_s_2$positive_scan, NA_real_)
z_nd_scan_a <- ifelse(seq_len(n_all) >= idx_start & df_s_2$positive_scan >= 0,
                      df_s_2$positive_scan, NA_real_)
z_nd_state  <- ifelse(df_s_2$positive_state >= 0,
                      df_s_2$positive_state, NA_real_)


# 2. 6尤度（正規3 + ベルヌーイ3）を縦積みしたINLA用データフレーム構築
make_block <- function(y_val, fam_col, time_vec, beta_tag, intercept_name = NULL, shift_val = 0) {
  n <- length(y_val)
  Y_mat <- matrix(NA_real_, nrow = n, ncol = 6)
  Y_mat[, fam_col] <- y_val
  
  out <- data.frame(
    t_rw2 = rep(NA_integer_, n),
    t_copy_sb = rep(NA_integer_, n),
    t_copy_sa = rep(NA_integer_, n),
    t_copy_st = rep(NA_integer_, n),
    C1_sb = rep(0, n),
    C1_sa = rep(0, n),
    C1_st = rep(0, n),
    delta_1_term = rep(0, n),
    delta_2_term = rep(0, n)
  )
  
  if (beta_tag == "rw2") {
    out$t_rw2 <- time_vec #time
  } else if (beta_tag == "copy_sb") {
    out$t_copy_sb <- time_vec
  } else if (beta_tag == "copy_sa") {
    out$t_copy_sa <- time_vec
  } else if (beta_tag == "copy_st") {
    out$t_copy_st <- time_vec
  }
  
  if (!is.null(intercept_name)) {
    out[[intercept_name]] <- 1
  }
  
  if (shift_val == 1) {
    out$delta_1_term <- 1
  } else if (shift_val == 2) {
    out$delta_2_term <- 1
  }
  
  list(Y = Y_mat, df = out)
}

t_seq <- seq_len(n_all)

# 列順: 1=ww_scan_b, 2=ww_scan_a, 3=ww_state, 4=nd_scan_b, 5=nd_scan_a, 6=nd_state
b1 <- make_block(y_ww_scan_b, 1, t_seq, "rw2",     intercept_name = NULL,       shift_val = 0)
b2 <- make_block(y_ww_scan_a, 2, t_seq, "rw2",     intercept_name = NULL,       shift_val = 1)
b3 <- make_block(y_ww_state,  3, t_seq, "rw2",     intercept_name = NULL,       shift_val = 2)
b4 <- make_block(z_nd_scan_b, 4, t_seq, "copy_sb", intercept_name = "C1_sb", shift_val = 0)
b5 <- make_block(z_nd_scan_a, 5, t_seq, "copy_sa", intercept_name = "C1_sa", shift_val = 0)
b6 <- make_block(z_nd_state,  6, t_seq, "copy_st", intercept_name = "C1_st", shift_val = 0)

Y_all <- rbind(b1$Y, b2$Y, b3$Y, b4$Y, b5$Y, b6$Y) #wastewater data
df_inla <- rbind(b1$df, b2$df, b3$df, b4$df, b5$df, b6$df) 
df_inla$Y <- Y_all




# 3.Setting a hyperparameter and prior distributions
s1_fixed <- 0.015
prec_rw2_fixed <- 1 / (s1_fixed^2)


# 例：PC事前分布（Penalized Complexity prior）で「標準偏差が 0.5 を超える確率は 5% 程度」と指定する場合
prior_sigma <- list(hyper = list(prec = list(prior = "pc.prec", param = c(0.5, 0.05))))

#Intercept for logistic model and delta
prior_fixed <- list(
  mean = list(C1_sb = -20, C1_sa = -20, C1_st = -20,
    delta_1_term = 0, delta_2_term = 0, default = 0),
  prec = list(C1_sb = 0.10, C1_sa = 0.10, C1_st = 0.10,
    delta_1_term = 1.0, delta_2_term = 1.0, default = 0.001)
)

#Slope for logistic model
hyper_copy <- list(beta = list(prior = "gaussian", param = c(4.0, 0.10), fixed = FALSE))


# 4. INLA 推定（config = TRUE が事後サンプル抽出に必須）
formula_inla <- Y ~ -1 + C1_sb + C1_sa + C1_st + delta_1_term + delta_2_term +
  f(t_rw2, model = "rw2", constr = FALSE, hyper = list(prec = list(initial = log(prec_rw2_fixed), fixed = TRUE))) +
  f(t_copy_sb, copy = "t_rw2", hyper = hyper_copy) +
  f(t_copy_sa, copy = "t_rw2", hyper = hyper_copy) +
  f(t_copy_st, copy = "t_rw2", hyper = hyper_copy)


fit_inla <- inla(
  formula = formula_inla,
  family = c("gaussian", "gaussian", "gaussian", "binomial", "binomial", "binomial"),
  data = df_inla,
  Ntrials = rep(1, nrow(df_inla)),
  control.family = list(
    prior_sigma, # 1列目: ww_scan_b（正規分布）
    prior_sigma, # 2列目: ww_scan_a（正規分布）
    prior_sigma, # 3列目: ww_state （正規分布）
    list(control.link = list(model = "logit")),
    list(control.link = list(model = "logit")),
    list(control.link = list(model = "logit"))
  ),
  control.fixed = prior_fixed,
  num.threads = "1:1",          # 1. 並列計算を1スレッドに固定し、丸め誤差によるブレを完全に防ぐ
  #control.inla = list(
    #strategy = "laplace",       # 2. デフォルトの簡略近似(simplified.laplace)ではなく高精度なラプラス近似を使う
    #int.strategy = "grid",      # 3. ハイパーパラメータの積分点（グリッド）を細かく固定して安定させる
    #tolerance = 1e-5            # 4. 最適化の収束判定をデフォルト(1e-5)より厳しくし、途中で止まるのを防ぐ
  #),
  control.compute = list(dic = TRUE, waic = TRUE, config = TRUE),
  control.predictor = list(compute = TRUE)
)

#Check prior distribution
#fit_inla$all.hyper$family[[1]]$hyper$theta1$prior


#-------------------------------------------------------------------------------------------------------------Result
summary(fit_inla)


#--------------------------------------------------------------------------------(1) intercept of logistic function & delta_1, delta_2
df_fixed_inla <- fit_inla$summary.fixed
print(df_fixed_inla[, c("mean", "sd", "0.025quant", "0.5quant", "0.975quant")])

#---------------------------------------------------------------------------------slope of logistic function
hp <- fit_inla$summary.hyperpar
beta_logistic_inla <- hp[
  c("Beta for t_copy_sb", "Beta for t_copy_sa", "Beta for t_copy_st"),
  c("mean", "sd", "0.025quant", "0.5quant", "0.975quant")
]
print(beta_logistic_inla)

#---------------------------------------------------------------------------------(2) Measurement error (sigma)
prec_names <- c(
  "Precision for the Gaussian observations",
  "Precision for the Gaussian observations[2]",
  "Precision for the Gaussian observations[3]"
)

sigma_list <- lapply(prec_names, function(nm) {
  marg_sigma <- inla.tmarginal(function(tau) 1 / sqrt(tau), fit_inla$marginals.hyperpar[[nm]])
  zs <- inla.zmarginal(marg_sigma, silent = TRUE)
  data.frame(
    mean         = zs$mean,
    sd           = zs$sd,
    `0.025quant` = zs$quant0.025,
    `0.5quant`   = zs$quant0.5,
    `0.975quant` = zs$quant0.975,
    check.names  = FALSE
  )
})

df_sigma_inla <- do.call(rbind, sigma_list)
rownames(df_sigma_inla) <- c("s2_scan_b", "s2_scan_a", "s2_state")
print(df_sigma_inla)





#----------------------------------Latent trend: x_t（t = 1..n_all

mu_inla <- fit_inla$summary.random$t_rw2[seq_len(n_all), c("ID", "mean", "sd", "0.025quant", "0.5quant", "0.975quant")]

# 各系列の線形予測子（平均値）の取り出し
idx_b1 <- 1:n_all
idx_b2 <- (n_all + 1):(2 * n_all)
idx_b3 <- (2 * n_all + 1):(3 * n_all)
idx_b4 <- (3 * n_all + 1):(4 * n_all)
idx_b5 <- (4 * n_all + 1):(5 * n_all)
idx_b6 <- (5 * n_all + 1):(6 * n_all)

lp_mean <- fit_inla$summary.linear.predictor$mean
fv_mean <- fit_inla$summary.fitted.values$mean # ベルヌーイ側は確率スケール（inv_logit済み）

df_pred_inla <- data.frame(
  t = seq_len(n_all),
  date = df_s_2$date,
  ww_scan_b_mean = lp_mean[idx_b1],
  ww_scan_a_mean = lp_mean[idx_b2],
  ww_state_mean  = lp_mean[idx_b3],
  dr_scan_b_mean = fv_mean[idx_b4],
  dr_scan_a_mean = fv_mean[idx_b5],
  dr_state_mean  = fv_mean[idx_b6]
)







#---------------------------------------------------------------------------------------- 5. Posterior predicted distribution of wastewater concentration and detection rate
set.seed(123)
n_samples <- 2000
ps <- inla.posterior.sample(n = n_samples, result = fit_inla)

inv_logit <- function(x) 1 / (1 + exp(-x))

# 各ドローの行列を格納（行 = 時点, 列 = 事後サンプル）
gen_ww_state_mat          <- matrix(NA_real_, nrow = n_all, ncol = n_samples)
gen_dr_state_mat          <- matrix(NA_real_, nrow = n_all, ncol = n_samples)
gen_ww_obs_state_mat      <- matrix(NA_real_, nrow = n_all, ncol = n_samples)

gen_ww_obs_scan_b_mat     <- matrix(NA_real_, nrow = idx_b, ncol = n_samples)
gen_dr_scan_b_mat         <- matrix(NA_real_, nrow = idx_b, ncol = n_samples)

gen_ww_obs_scan_a_mat     <- matrix(NA_real_, nrow = idx_a, ncol = n_samples)
gen_dr_scan_a_mat         <- matrix(NA_real_, nrow = idx_a, ncol = n_samples)

# 潜在変数の行位置を取得
latent_names <- rownames(ps[[1]]$latent)
idx_mu_latent <- match(paste0("t_rw2:", seq_len(n_all)), latent_names)
idx_d1_latent <- match("delta_1_term:1", latent_names)
idx_d2_latent <- match("delta_2_term:1", latent_names)
idx_c1_sb_lat <- match("int_nd_sb:1", latent_names)
idx_c1_sa_lat <- match("int_nd_sa:1", latent_names)
idx_c1_st_lat <- match("int_nd_st:1", latent_names)

m_start <- idx_b + 1

for (s in seq_len(n_samples)) {
  lat <- ps[[s]]$latent[, 1]
  hp_s <- ps[[s]]$hyperpar
  
  mu_s <- lat[idx_mu_latent]
  d1_s <- lat[idx_d1_latent]
  d2_s <- lat[idx_d2_latent]
  
  c1_sb_s <- lat[idx_c1_sb_lat]
  c1_sa_s <- lat[idx_c1_sa_lat]
  c1_st_s <- lat[idx_c1_st_lat]
  
  c2_sb_s <- hp_s["Beta for t_copy_sb"]
  c2_sa_s <- hp_s["Beta for t_copy_sa"]
  c2_st_s <- hp_s["Beta for t_copy_st"]
  
  # 精度 tau -> 標準偏差 sigma (= Stan の s2_*)
  s2_scan_b_s <- 1 / sqrt(hp_s["Precision for the Gaussian observations"])
  s2_scan_a_s <- 1 / sqrt(hp_s["Precision for the Gaussian observations[2]"])
  s2_state_s  <- 1 / sqrt(hp_s["Precision for the Gaussian observations[3]"])
  
  # generated_ww_state = mu + delta_2
  ww_st_s <- mu_s + d2_s
  gen_ww_state_mat[, s] <- ww_st_s
  
  # generated_dr_state = inv_logit(c1_state + c2_state * mu)
  gen_dr_state_mat[, s] <- inv_logit(c1_st_s + c2_st_s * mu_s)
  
  # generated_ww_observed_state[k] = normal_rng(generated_ww_state[k], s2_state)
  gen_ww_obs_state_mat[, s] <- rnorm(n = n_all, mean = ww_st_s, sd = s2_state_s)
  
  # for (k in 1:idx_b)
  if (idx_b >= 1) {
    k_idx <- seq_len(idx_b)
    gen_ww_obs_scan_b_mat[, s] <- rnorm(n = idx_b, mean = mu_s[k_idx], sd = s2_scan_b_s)
    gen_dr_scan_b_mat[, s]     <- inv_logit(c1_sb_s + c2_sb_s * mu_s[k_idx])
  }
  
  # for (j in 1:idx_a), idx_mu = m + j - 1
  if (idx_a >= 1) {
    j_idx <- seq_len(idx_a)
    mu_idx_a <- m_start + j_idx - 1
    gen_ww_obs_scan_a_mat[, s] <- rnorm(n = idx_a, mean = mu_s[mu_idx_a] + d1_s, sd = s2_scan_a_s)
    gen_dr_scan_a_mat[, s]     <- inv_logit(c1_sa_s + c2_sa_s * mu_s[mu_idx_a])
  }
}

#-----------------------------------------------------------------------------------------Summary of statistics and Data Frame
summarize_draws <- function(mat) {
  qs <- apply(mat, 1, quantile, probs = c(0.025, 0.5, 0.975), na.rm = TRUE)
  data.frame(
    mean       = rowMeans(mat, na.rm = TRUE),
    sd         = apply(mat, 1, sd, na.rm = TRUE),
    `0.025quant` = qs["2.5%", ],
    `0.5quant`   = qs["50%", ],
    `0.975quant` = qs["97.5%", ],
    check.names  = FALSE
  )
}

sum_ww_state     <- summarize_draws(gen_ww_state_mat)
sum_dr_state     <- summarize_draws(gen_dr_state_mat)
sum_ww_obs_state <- summarize_draws(gen_ww_obs_state_mat)

sum_ww_obs_scan_b <- summarize_draws(gen_ww_obs_scan_b_mat)
sum_dr_scan_b     <- summarize_draws(gen_dr_scan_b_mat)

sum_ww_obs_scan_a <- summarize_draws(gen_ww_obs_scan_a_mat)
sum_dr_scan_a     <- summarize_draws(gen_dr_scan_a_mat)

# 全期間（1:n_all）に並べた統合テーブル（scan_b は 1:idx_b、scan_a は (idx_b+1):n_all に配置）
pad_to_nall <- function(df_sub, rows_target) {
  out <- matrix(NA_real_, nrow = n_all, ncol = ncol(df_sub))
  colnames(out) <- colnames(df_sub)
  out_df <- as.data.frame(out, check.names = FALSE)
  if (length(rows_target) > 0) {
    out_df[rows_target, ] <- df_sub
  }
  out_df
}

df_pp_all <- bind_cols(data.frame(t = seq_len(n_all), date = df_s_2$date), add_prefix = NULL)

add_pref <- function(df_s, pref) {setNames(df_s, paste0(pref, "_", colnames(df_s)))}



#----------------------------------------------------------Data frame
df_pp_summary <- bind_cols(
  data.frame(t = seq_len(n_all), date = df_s_2$date),
  add_pref(sum_ww_state, "generated_ww_state"),
  add_pref(sum_dr_state, "generated_dr_state"),
  add_pref(sum_ww_obs_state, "generated_ww_observed_state"),
  add_pref(pad_to_nall(sum_ww_obs_scan_b, seq_len(idx_b)), "generated_ww_observed_scan_b"),
  add_pref(pad_to_nall(sum_dr_scan_b, seq_len(idx_b)), "generated_dr_scan_b"),
  add_pref(pad_to_nall(sum_ww_obs_scan_a, idx_b + seq_len(idx_a)), "generated_ww_observed_scan_a"),
  add_pref(pad_to_nall(sum_dr_scan_a, idx_b + seq_len(idx_a)), "generated_dr_scan_a")
)


df_pp <- df_pp_summary %>% select(generated_ww_observed_state_0.025quant, generated_ww_observed_state_0.5quant, generated_ww_observed_state_0.975quant,
                                  generated_dr_state_0.025quant, generated_dr_state_0.5quant, generated_dr_state_0.975quant,
                                  generated_ww_observed_scan_b_0.025quant, generated_ww_observed_scan_b_0.5quant, generated_ww_observed_scan_b_0.975quant,
                                  generated_dr_scan_b_0.025quant, generated_dr_scan_b_0.5quant, generated_dr_scan_b_0.975quant,
                                  generated_ww_observed_scan_a_0.025quant, generated_ww_observed_scan_a_0.5quant, generated_ww_observed_scan_a_0.975quant,
                                  generated_dr_scan_a_0.025quant, generated_dr_scan_a_0.5quant, generated_dr_scan_a_0.975quant)

df_pp_2 <- df_pp %>%  mutate(
    low_dr_state = generated_dr_state_0.025quant,
    median_dr_state = generated_dr_state_0.5quant,
    upr_dr_state = generated_dr_state_0.975quant,
    low_dr_scan = coalesce(generated_dr_scan_b_0.025quant, generated_dr_scan_a_0.025quant),
    median_dr_scan = coalesce(generated_dr_scan_b_0.5quant, generated_dr_scan_a_0.5quant),
    upr_dr_scan = coalesce(generated_dr_scan_b_0.975quant, generated_dr_scan_a_0.975quant),
    low_ww_state = generated_ww_observed_state_0.025quant,
    median_ww_state = generated_ww_observed_state_0.5quant,
    upr_ww_state = generated_ww_observed_state_0.975quant,
    low_ww_scan = coalesce(generated_ww_observed_scan_b_0.025quant, generated_ww_observed_scan_a_0.025quant),
    median_ww_scan = coalesce(generated_ww_observed_scan_b_0.5quant, generated_ww_observed_scan_a_0.5quant),
    upr_ww_scan = coalesce(generated_ww_observed_scan_b_0.975quant, generated_ww_observed_scan_a_0.975quant)
    )




#-----------------------------------------------------------------------------------------------------------------------Figure
data_fig <- cbind(df_s_2, df_pp_2)


plot_dr <- ggplot(data_fig, aes(x = as.Date(date))) + 
  geom_ribbon(aes(ymin = low_dr_state, ymax = upr_dr_state), fill = "#02818A", alpha = 0.2)  + 
  geom_ribbon(aes(ymin = low_dr_scan, ymax = upr_dr_scan), fill = "#FEB24C", alpha = 0.4) + 
  geom_line(aes(y = median_dr_state), color = "#02818A", size = 1) +
  geom_line(aes(y = median_dr_scan), color = "#EC7014", size = 1) + 
  geom_point(aes(y = positive_state), shape = 23, fill = "#02818A", colour = "black", alpha = 0.6) +
  geom_point(aes(y = positive_scan), shape = 23, fill = "#FEB24C", colour = "black", alpha = 0.6) + 
  labs(x = "Date", y = "wastewater concentration") + 
  scale_x_date(limits = c(as.Date("2023-03-01"), as.Date("2026-06-01")), date_breaks = "4 months", date_labels = "%b") + 
  scale_y_continuous(limits = c(0.0, 1.05), breaks = seq(0.0, 1.0, 0.25)) +
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "white", color = NA), 
    axis.title.x  = element_blank(),     
    axis.text.x   = element_blank(),    
    axis.ticks.x  = element_blank(),     
    axis.title.y  = element_blank(), 
    axis.line = element_line(linewidth = 0.5, lineend = "square"),
    axis.line.x   = element_blank(), 
    text = element_text(colour = "black", size = 11),
    legend.position = "none",
    axis.ticks = element_line(linewidth = 0.5),
    axis.ticks.length = unit(-2, "mm")
  )
plot_dr



plot_ww <- ggplot(data_fig, aes(x = as.Date(date))) + 
  geom_ribbon(aes(ymin = low_ww_state, ymax = upr_ww_state), fill = "#02818A", alpha = 0.2)  + 
  geom_ribbon(aes(ymin = low_ww_scan, ymax = upr_ww_scan), fill = "#FEB24C", alpha = 0.4) + 
  geom_line(aes(y = median_ww_state), color = "#02818A", size = 1) +
  geom_line(aes(y = median_ww_scan), color = "#EC7014", size = 1) + 
  geom_point(aes(y = log10(ww_obs_state)), shape = 23, fill = "#02818A", colour = "black", alpha = 0.6) + 
  geom_point(aes(y = log10(ww_obs_scan)), shape = 23, fill = "#FEB24C", colour = "black", alpha = 0.6) +
  labs(x = "Date", y = "wastewater concentration") + 
  scale_x_date(limits = c(as.Date("2023-03-01"), as.Date("2026-06-01")), date_breaks = "4 months", date_labels = "%b") + 
  scale_y_continuous(limits = c(1.0, 7.0), breaks = seq(2.5, 6.5, 2)) +
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "white", color = NA), 
    #axis.title.x  = element_blank(),     
    #axis.text.x   = element_blank(),    
    #axis.ticks.x  = element_blank(),     
    axis.title.y  = element_blank(), 
    axis.line = element_line(linewidth = 0.5, lineend = "square"),
    #axis.line.x   = element_blank(), 
    text = element_text(colour = "black", size = 11),
    legend.position = "none",
    axis.ticks = element_line(linewidth = 0.5),
    axis.ticks.length = unit(-2, "mm")
  )
plot_ww


#660*450
panel <- plot_grid(
  plot_dr, plot_ww,  ncol = 1,
  align = "v",
  rel_heights = c(1.0, 1.15)
)
panel




write.csv(x = data_fig, file = "C:/CDC_WastewaterSurveillance/20261128_INLA_ww_site_114.csv")







"#08519C", "#FEC44F", "#006D2C", "#FEB24C", "#B30000", "thistle1", "lightskyblue3"
"#882255", "#0868AC" 



"YlOrRd"
"#FFFFCC" "#FFEDA0" "#FED976" "#FEB24C" "#FD8D3C" "#FC4E2A" "#E31A1C" "#BD0026" "#800026"
"YlOrBr"
"#FFFFE5" "#FFF7BC" "#FEE391" "#FEC44F" "#FE9929" "#EC7014" "#CC4C02" "#993404" "#662506"
"YlGnBu"
"#FFFFD9" "#EDF8B1" "#C7E9B4" "#7FCDBB" "#41B6C4" "#1D91C0" "#225EA8" "#253494" "#081D58"
"YlGn"
"#FFFFE5" "#F7FCB9" "#D9F0A3" "#ADDD8E" "#78C679" "#41AB5D" "#238443" "#006837" "#004529"
"Reds"
"#FFF5F0" "#FEE0D2" "#FCBBA1" "#FC9272" "#FB6A4A" "#EF3B2C" "#CB181D" "#A50F15" "#67000D"
"RdPu"
"#FFF7F3" "#FDE0DD" "#FCC5C0" "#FA9FB5" "#F768A1" "#DD3497" "#AE017E" "#7A0177" "#49006A"
"Purples"
"#FCFBFD" "#EFEDF5" "#DADAEB" "#BCBDDC" "#9E9AC8" "#807DBA" "#6A51A3" "#54278F" "#3F007D"
"PuRd" 
"#F7F4F9" "#E7E1EF" "#D4B9DA" "#C994C7" "#DF65B0" "#E7298A" "#CE1256" "#980043" "#67001F"
"PuBuGn"
"#FFF7FB" "#ECE2F0" "#D0D1E6" "#A6BDDB" "#67A9CF" "#3690C0" "#02818A" "#016C59" "#014636"
"PuBu"
"#FFF7FB" "#ECE7F2" "#D0D1E6" "#A6BDDB" "#74A9CF" "#3690C0" "#0570B0" "#045A8D" "#023858"
#OrRd
"#FFF7EC" "#FEE8C8" "#FDD49E" "#FDBB84" "#FC8D59" "#EF6548" "#D7301F" "#B30000" "#7F0000"
"Oranges"
"#FFF5EB" "#FEE6CE" "#FDD0A2" "#FDAE6B" "#FD8D3C" "#F16913" "#D94801" "#A63603" "#7F2704"
"Greys"
"#FFFFFF" "#F0F0F0" "#D9D9D9" "#BDBDBD" "#969696" "#737373" "#525252" "#252525" "#000000"

