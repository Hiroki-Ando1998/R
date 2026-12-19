# Version management & update

### (A) Save pakcages in a appopriate folder
ライブラリ保存先を OneDrive外・半角英数字のみ のフォルダにする:
1. C:\R_package など、日本語やスペースを含まないフォルダを手動で作成する。
2. Windowsのスタートメニューで「環境変数」と検索し、「環境変数を編集」を開く。
3. ユーザー環境変数にある R_LIBS_USER を選択して「編集」をクリックし、値を C:\R_package に変更して「OK」を押す（なければ「新規」で作成）。
4. R / RStudio を完全に再起動し、コンソールで以下を実行する。

```r
.libPaths()
```
先頭（[1]）に "C:/R_package" が表示されていれば切り替え成功。

### (B) Version check
```r
R.version.string
R.version[c("version.string", "platform", "os")]
packageVersion("INLA")
packageVersion("rstan")
packageVersion("ggplot2")
packageVersion("dplyr")
```

1. Install [New Version: click .exe](https://cran.r-project.org/bin/windows/base/old/) (or [website](https://www.r-project.org/))
2. If necessary, delete all packages from the default local library folder (check .libPaths()).
3. Install updated R packages compatible with the latest R version.

```r
target_lib <- .libPaths()[1]
install.packages(c("dplyr", "tidyr", "plyr", "ggplot2", "cowplot", "readr", "rstan", "rstudioapi", "fmesher"), lib = target_lib)
install.packages("sn")


# 2INLA を公式リポジトリから target_lib へインストール
install.packages("INLA", repos = c(getOption("repos"), INLA = "https://inla.r-inla-download.org/R/stable"),
  dep = FALSE,  lib = target_lib)

library(dplyr)
library(tidyr)
library(plyr)
library(ggplot2)
library(cowplot)
library(readr)
library(INLA)
library(rstan)
```


# Overview
This repository serves as a personal notebook in which I recorded my learning process as a beginner in R. It includes the following contents.
1. [Data organization](https://github.com/Hiroki-Ando1998/R/tree/main/Data_organization): Methods for cleaning, seeing basic statistics and transforming raw data into analyzable formats in R.
2. [Data graphic](https://github.com/Hiroki-Ando1998/R/tree/main/ggplot2): Techniques for data visualization using ggplot2, including customization of plots and graphical elements.
3. [Generalized linear model](https://github.com/Hiroki-Ando1998/R/tree/main/Generalized%20linear%20model): Implementation and interpretation of GLMs such as linear, logistic, and Poisson regression models.
4. [Statistcial test & Epidemiological study design](https://github.com/Hiroki-Ando1998/R/tree/main/Statistical%20tests%20%26%20epidemiological%20study%20design): Basic statistical hypothesis testing and principles of study design in epidemiological research.
5. [State-space modeling]: Modeling of dynamic systems with latent variables using state-space and Bayesian approaches.

## 1. Data organization
A central framework of data organization in R is the tidyverse, especially the package dplyr. Alongside it, tidyr focuses on reshaping data between wide and long formats, handling missing values, and ensuring that datasets follow the “tidy data” structure where each variable is a column and each observation is a row. For data import and string handling, packages like readr and stringr are commonly used, making it easier to read large datasets and clean textual variables in a consistent way. The design philosophy of the tidyverse is to make data preparation readable, chainable, and close to natural language through the pipe operator %>%. For large-scale data processing, packages like data.table are often preferred because they are faster and more memory-efficient, especially for big datasets. In [this file](https://github.com/Hiroki-Ando1998/R/tree/main/Data_organization), functions I often uses are shown. 

## 2. Figures with ggplot2
In R, there are several ways to create visualizations (e.g., ggblend, ggnewscale, and gganimate), ggplot2 is one of the most widely used and influential approaches ([Cook book 2nd Edition](https://rc2e.com/inputandoutput#recipe-readexcel)). When creating figures for academic papers using ggplot2, it is important to pay attention to the figure size. In many scientific journals:
- Full text width ≈ 17–18 cm (single-column full width)
- Page height (usable text area) is typically around:23–24 cm

Since we should size figures based on column width, I always make figures in R with (width, height) = (**630cm**, 440cm)

## 3. Generalized liner model
