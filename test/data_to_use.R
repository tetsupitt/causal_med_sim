library(haven)
library(tidyverse)

jobs_dat <- read_dta("clean_data/Jobs-NoMiss-Cont.dta")

glimpse(jobs_dat)

map(jobs_dat, ~sum(is.na(.)))


covs <- jobs_dat %>%
  dplyr::select(-c(treat, treat_num, job_seek, job_dich, job_disc, depress2))
