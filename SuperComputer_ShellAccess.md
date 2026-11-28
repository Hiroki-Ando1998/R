
<img width="719" height="96" alt="image" src="https://github.com/user-attachments/assets/fcaf3c0d-2b19-4c59-9ac6-d033597d464a" />


(1) junonia に接続したら、まず srun --pty bash で計算ノードへ移動して(数分かかる)、作業ディレクトリへ移動する。
```
srun --pty bash
cd ~
```

(2) 共有ライブラリパス（LD_LIBRARY_PATH）を通す: 
計算ノードに入った直後は LD_LIBRARY_PATH に GDAL 3.8.5 / GEOS 3.9.5 / PROJ 9.4.0 / SQLite 3.45 のライブラリが入っていないため、sf や関連パッケージを読み込む前に export する。

```
export　LD_LIBRARY_PATH=/opt/ohpc/pub/apps/gdal/3.8.5/lib64:/opt/ohpc/pub/apps/gdal/3.8.5/lib:/opt/ohpc/pub/apps/geos/3.9.5/lib:/opt/ohpc/pub/apps/proj/9.4.0/lib64:/opt/ohpc/pub/apps/sqlite/3.45/lib:$LD_LIBRARY_PATH
```

```
# 必要ならExportすべきものの確認
ls -d /opt/ohpc/pub/apps/gdal/* /opt/ohpc/pub/apps/geos/* /opt/ohpc/pub/apps/proj/* /opt/ohpc/pub/apps/sqlite/* 2>/dev/null
ls -ld /opt/ohpc/pub/apps/gdal/3.8.5/lib* /opt/ohpc/pub/apps/geos/3.9.5/lib* /opt/ohpc/pub/apps/proj/9.4.0/lib* /opt/ohpc/pub/apps/sqlite/3.45/lib* 2>/dev/null
```

(3) R スクリプトを実行する
```
省略可能
/opt/ohpc/pub/apps/R/4.5.2/bin/Rscript run_iav_inla_no_ww_int.R > run_iav_inla_v2.log 2>&1 &
```

```
実際のコードの例
cat << 'EOF' > run_iav_inla_no_ww_int.R
.libPaths(c("/home/u31/hirokiando/R/library", .libPaths()))

library(dplyr)
library(readr)
library(INLA)

# 1. データ読み込みと時点インデックス作成
df_s_2 <- read.csv("df_IAV_site_114.csv")
df_s_2$date <- as.Date(df_s_2$date)

n_all <- nrow(df_s_2)
idx_start <- which(df_s_2$date == as.Date("2024-11-26"))
idx_b <- idx_start - 1
idx_a <- n_all - idx_b

cat("n_all:", n_all, "idx_start:", idx_start, "idx_b:", idx_b, "idx_a:", idx_a, "\n")

# 各観測系列のベクトル作成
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
    int_nd_sb = rep(0, n),
    int_nd_sa = rep(0, n),
    int_nd_st = rep(0, n),
    delta_1_term = rep(0, n),
    delta_2_term = rep(0, n)
  )

  if (beta_tag == "rw2") {
    out$t_rw2 <- time_vec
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
b4 <- make_block(z_nd_scan_b, 4, t_seq, "copy_sb", intercept_name = "int_nd_sb", shift_val = 0)
b5 <- make_block(z_nd_scan_a, 5, t_seq, "copy_sa", intercept_name = "int_nd_sa", shift_val = 0)
b6 <- make_block(z_nd_state,  6, t_seq, "copy_st", intercept_name = "int_nd_st", shift_val = 0)

Y_all <- rbind(b1$Y, b2$Y, b3$Y, b4$Y, b5$Y, b6$Y)
df_inla <- rbind(b1$df, b2$df, b3$df, b4$df, b5$df, b6$df)
df_inla$Y <- Y_all

# 3. ハイパーパラメータ設定
s1_fixed <- 0.015
prec_rw2_fixed <- 1 / (s1_fixed^2)

hyper_copy <- list(
  beta = list(
    prior = "gaussian",
    param = c(2.7, 0.25),
    fixed = FALSE
  )
)

# 4. モデル式と INLA 実行
formula_inla <- Y ~ -1 +
  int_nd_sb + int_nd_sa + int_nd_st +
  delta_1_term + delta_2_term +
  f(t_rw2, model = "rw2", constr = FALSE,
    hyper = list(prec = list(initial = log(prec_rw2_fixed), fixed = TRUE))) +
  f(t_copy_sb, copy = "t_rw2", hyper = hyper_copy) +
  f(t_copy_sa, copy = "t_rw2", hyper = hyper_copy) +
  f(t_copy_st, copy = "t_rw2", hyper = hyper_copy)

fit_inla <- inla(
  formula = formula_inla,
  family = c("gaussian", "gaussian", "gaussian", "binomial", "binomial", "binomial"),
  data = df_inla,
  Ntrials = rep(1, nrow(df_inla)),
  control.compute = list(dic = TRUE, waic = TRUE, config = TRUE),
  control.predictor = list(compute = TRUE)
)

# 5. 結果確認とパラメータ・予測値の整理
print(summary(fit_inla))

df_fixed_inla <- fit_inla$summary.fixed
cat("\n--- Fixed effects (int_nd_* and delta_*) ---\n")
print(round(df_fixed_inla[, c("mean", "sd", "0.025quant", "0.5quant", "0.975quant")], 4))

hp <- fit_inla$summary.hyperpar
cat("\n--- Hyperparameters (precisions and copy slopes Beta) ---\n")
print(round(hp[, c("mean", "sd", "0.025quant", "0.5quant", "0.975quant")], 4))

g_idx <- grep("^Precision for the Gaussian observations", rownames(hp))
sigma_inla <- data.frame(
  param  = c("s2_scan_b", "s2_scan_a", "s2_state"),
  mean   = 1 / sqrt(hp[g_idx, "mean"]),
  sd     = 1 / sqrt(hp[g_idx, "sd"]),
  median = 1 / sqrt(hp[g_idx, "0.5quant"]),
  q025   = 1 / sqrt(hp[g_idx, "0.975quant"]),
  q975   = 1 / sqrt(hp[g_idx, "0.025quant"])
)
cat("\n--- Observation noise SD (sigma) ---\n")
print(sigma_inla)

mu_inla <- fit_inla$summary.random$t_rw2[seq_len(n_all), c("ID", "mean", "sd", "0.025quant", "0.5quant", "0.975quant")]

idx_b1 <- 1:n_all
idx_b2 <- (n_all + 1):(2 * n_all)
idx_b3 <- (2 * n_all + 1):(3 * n_all)
idx_b4 <- (3 * n_all + 1):(4 * n_all)
idx_b5 <- (4 * n_all + 1):(5 * n_all)
idx_b6 <- (5 * n_all + 1):(6 * n_all)

lp_mean <- fit_inla$summary.linear.predictor$mean
fv_mean <- fit_inla$summary.fitted.values$mean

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

saveRDS(list(
  fit = fit_inla,
  fixed = df_fixed_inla,
  hyperpar = hp,
  sigma = sigma_inla,
  mu = mu_inla,
  pred = df_pred_inla
), file = "fit_inla_site_114_v2.rds")
cat("SAVED fit_inla_site_114_v2.rds\n")
EOF

/opt/ohpc/pub/apps/R/4.5.2/bin/Rscript run_iav_inla_no_ww_int.R > run_iav_inla_v2.log 2>&1 &
sleep 3
cat run_iav_inla_v2.log

```

(4) 進捗と結果を確認する
```
ps -u "$USER" -o pid,stat,etime,cmd | grep -E "R|inla" || true
cat run_iav_inla_v2.log
ls -lh fit_inla_site_114_v2.rds
```
