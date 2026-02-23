library(tidyverse)

exposure_recode <- function(x){
  case_when(
    x == -131 ~ 0.5, 
    x == -141 ~ 1, 
    .default = 0
  )
}

dat_occu_c <- dat_occu |> 
  filter(!is.na(n_22599_0_0)) |> # remove people without employment history data
  select(ID_71392=n_eid, 
         n_job = n_22599_0_0,    # 22599	Number of jobs held
         starts_with('n_22602'), # 22602	Year job started
         starts_with('n_22603'), # 22603	Year job ended
         starts_with('n_22604'), # 22604	Work hours - lumped category
         starts_with('n_22605'), # 22605	Work hours per week - exact value
         
         starts_with('n_22601'), # 22601	Job coding
         starts_with('n_22617'), # 22617	Job code - historical
         
         starts_with('n_22606'), # 22606	Workplace very noisy
         starts_with('n_22607'), # 22607	Workplace very cold
         starts_with('n_22608'), # 22608	Workplace very hot
  ) |> 
  rename_with(~str_replace(.x, '_0_', '.')) |> 
  pivot_longer(cols=starts_with('n_2'), # convert to long format
               names_to=c('.value', 'instance'), names_sep='\\.')

dat_occu_c <- dat_occu_c |> 
  filter(!is.na(n_22602)) |> 
  transmute(
    ID_71392, 
    year_start=n_22602, 
    year_end  =if_else(n_22603==-313, 9999, n_22603), 
    weekly_hour=case_when(
      !is.na(n_22605)  ~ n_22605, 
      n_22604 == -1520 ~ 17.5, 
      n_22604 == -2030 ~ 25  , 
      n_22604 == -3040 ~ 35  , 
      n_22604 ==  4000 ~ 45  , 
      .default = NA), 
    jobcode=n_22601, jobcode2=n_22617, 
    jobclass=if_else(jobcode2 |> str_sub(1, 1) |> as.numeric() <= 3, 0, 1), # manager/professional/assoc prof = 0; others = 1
    across(n_22606:n_22615, exposure_recode)
  ) |> 
  rename(
    env_noise    =n_22606, 
    env_cold     =n_22607, 
    env_hot      =n_22608, 
  )

# merge with overall data for year of baseline assessment
dat_occu_c <- read_csv('../!data/7155_71392_bridge_full.csv') |> 
  rename(eid=ID_7155) |> 
  right_join(dat_occu_c, by='ID_71392')  |> 
  left_join(dat |> 
              transmute(eid, blyear=as_date(adate) |> year()), by='eid')


# count cumulative exposure

dat_occu_indi <- dat_occu_c |> 
  filter(year_start <= blyear) |> 
  mutate(
    year_end=if_else(year_end > blyear, blyear, year_end), 
    FTEyear=((year_end - year_start) * weekly_hour / 35), 
  ) |> 
  summarise(
    n_job=n(), 
	tota_year=sum(year_end - year_start), 
	total_FTE=sum(FTEyear), 
    jobclass_total=mean(jobclass), 
	across(env_noise:env_hot, ~sum(.x * FTEyear)), 
    .by=eid)


datc <- dat_occu_indi |> 
  left_join(dat, by='eid') |> 
  mutate(
    phq=phq.i2 + phq.i1 + phq.i4 + phq.i8 - 4, 
    phq_z=phq |> scale() |> as.numeric(), 
    phq_b=(phq >= 6)*1, 
    across(starts_with('env_'), ~.x/10         , .names='{.col}_s'), # scale to per 10-year increase
  )

save(list='datc', file='cleaned_data.RData')
