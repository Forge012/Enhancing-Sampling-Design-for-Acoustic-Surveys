#100 repetitions for Within-file subsampling==========================
library(readxl)
library(dplyr)
library(purrr)
library(writexl)
library(progress)
library(doParallel)
library(foreach)
library(tidyr)
library(dplyr)
library(stringr)
library(writexl)

Data <- read_excel("D:/Desktop/Papers/Data.xlsx", sheet = "B")
set.seed(123)

output_excel <- "sampling_results.xlsx"
error_log_file <- "error_log.txt"
n_replicates <- 100
n_cores <- 4

sampling_schemes <- list(
  "cont_15min" = list(type = "continuous", duration = 15*60),
  "cont_10min" = list(type = "continuous", duration = 10*60),
  "cont_5min"  = list(type = "continuous", duration = 5*60),
  "cont_2.5min"= list(type = "continuous", duration = 2.5*60),
  "cont_1min"  = list(type = "continuous", duration = 60),
  "cont_30s"   = list(type = "continuous", duration = 30),
  "int_15min_3x5min"   = list(type = "intermittent", n_seg=3,  seg_dur=5*60),
  "int_15min_6x2.5min" = list(type = "intermittent", n_seg=6,  seg_dur=2.5*60),
  "int_15min_15x1min"  = list(type = "intermittent", n_seg=15, seg_dur=60),
  "int_15min_30x30s"   = list(type = "intermittent", n_seg=30, seg_dur=30),
  "int_10min_2x5min"   = list(type = "intermittent", n_seg=2,  seg_dur=5*60),
  "int_10min_4x2.5min" = list(type = "intermittent", n_seg=4,  seg_dur=2.5*60),
  "int_10min_10x1min"  = list(type = "intermittent", n_seg=10, seg_dur=60),
  "int_10min_20x30s"   = list(type = "intermittent", n_seg=20, seg_dur=30),
  "int_5min_2x2.5min"  = list(type = "intermittent", n_seg=2,  seg_dur=2.5*60),
  "int_5min_5x1min"    = list(type = "intermittent", n_seg=5,  seg_dur=60),
  "int_5min_10x30s"    = list(type = "intermittent", n_seg=10, seg_dur=30),
  "int_2.5min_5x30s"   = list(type = "intermittent", n_seg=5,  seg_dur=30),
  "int_1min_2x30s"     = list(type = "intermittent", n_seg=2,  seg_dur=30)
)

if (file.exists(error_log_file)) file.remove(error_log_file)
cat("Error Log - Start Time:", format(Sys.time()), "\n\n", file = error_log_file)

continuous_sampling <- function(file_data, duration) {
  tryCatch({
    total_duration <- 1800
    if (nrow(file_data) == 0) return(0)
    start_time <- runif(1, 0, total_duration - duration)
    end_time <- start_time + duration
    sampled_data <- file_data %>% filter(`File Offset (s)` >= start_time & `File Offset (s)` <= end_time)
    length(unique(sampled_data$latin))
  }, error=function(e){
    cat("Continuous_sampling Error:", conditionMessage(e), "\n", file=error_log_file, append=TRUE)
    return(NA)
  })
}

intermittent_sampling <- function(file_data, n_seg, seg_dur) {
  tryCatch({
    total_duration <- 1800
    if (nrow(file_data) == 0) return(0)
    if (n_seg <= 0 || seg_dur <= 0) return(NA_real_)
    if (n_seg * seg_dur > total_duration) return(NA_real_)
    
    free_len <- total_duration - n_seg * seg_dur
    y <- sort(runif(n_seg, 0, free_len))
    starts <- y + (0:(n_seg - 1)) * seg_dur 
    sampled_data <- purrr::map_dfr(
      starts,
      ~ dplyr::filter(
        file_data,
        `File Offset (s)` >= .x,
        `File Offset (s)` <  .x + seg_dur
      )
    )
    
    length(unique(sampled_data$latin))
  }, error = function(e) {
    cat("Intermittent_sampling Error:", conditionMessage(e), "\n", file = error_log_file, append = TRUE)
    NA_real_
  })
}

calc_stats <- function(values) {
  mean_val <- mean(values, na.rm=TRUE)
  sd_val <- sd(values, na.rm=TRUE)
  zeros_prop <- sum(values==0, na.rm=TRUE)/length(values)
  cv_val <- ifelse(mean_val>0, sd_val/mean_val, NA)
  median_val <- median(values, na.rm=TRUE)
  iqr_val <- IQR(values, na.rm=TRUE)
  c(mean=mean_val, sd=sd_val, zeros=zeros_prop, cv=cv_val, median=median_val, iqr=iqr_val)
}

file_names <- unique(Data$`Begin File`)
n_files <- length(file_names)
n_schemes <- length(sampling_schemes)
total_tasks <- n_files * n_schemes * n_replicates

pb <- progress_bar$new(
  format="[:bar] :percent | :current/:total | Remaining time: :eta",
  total=total_tasks, width=100
)

cl <- makeCluster(n_cores)
registerDoParallel(cl)

results_list <- list()

for(file in file_names) {
  file_data <- Data %>% filter(`Begin File`==file)
  file_res <- data.frame(Begin_File=file)
  
  for(scheme_name in names(sampling_schemes)) {
    scheme <- sampling_schemes[[scheme_name]]
    
    richness_values <- foreach(j=1:n_replicates, .combine=c, .packages=c("dplyr","purrr")) %dopar% {
      if(scheme$type=="continuous") {
        continuous_sampling(file_data, scheme$duration)
      } else {
        intermittent_sampling(file_data, scheme$n_seg, scheme$seg_dur)
      }
    }
    
    stats <- calc_stats(richness_values)
    file_res[paste0(scheme_name,"_",names(stats))] <- stats

    pb$tick(n_replicates)
  }
  
  results_list[[file]] <- file_res
}

stopCluster(cl)

final_results <- bind_rows(results_list)
write_xlsx(final_results, output_excel)

long_results <- final_results %>%
  pivot_longer(
    cols = -Begin_File,
    names_pattern = "(.+)_(mean|sd|zeros|cv|median|iqr)$",
    names_to = c("scheme", "stat"),
    values_to = "value"
  ) %>%
  mutate(
    type = ifelse(grepl("^cont_", scheme), "cont", "int"),
    scheme = sub("^(cont_|int_)", "", scheme),
    duration = str_extract(scheme, "\\d*\\.?\\d+min")
  )

wide_results <- long_results %>%
  pivot_wider(
    names_from = stat,
    values_from = value
  )

write_xlsx(wide_results, "sampling_results_wide_final.xlsx")

#100 repetitions for Across-file subsampling===========================
Data <- read_excel("D:/Desktop/Papers/Data.xlsx", sheet = "B")
library(data.table)
library(purrr)
library(writexl)
library(progress)

set.seed(123)
output_excel <- "sampling_results.xlsx"
rare_output_excel <- "rare_species_results.xlsx"
error_log_file <- "error_log.txt"
n_replicates <- 100 

rare_species_list <- c("Accipitervirgatus", "Chelidorhynxhypoxanthus", "Culicicapaceylonensis",
                       "Ficedulahyperythra", "Hierococcyxsparverioides", "Horornisflavolivaceus",
                       "Lioparuschrysotis", "Motacillaalba", "Pnoepygapusilla",
                       "Procarduelisnipalensis", "Tragopantemminckii", "Troglodytestroglodytes")

sampling_schemes <- list(
  "cont_15min" = list(type="continuous", duration=15*60),
  "cont_10min" = list(type="continuous", duration=10*60),
  "cont_5min"  = list(type="continuous", duration=5*60),
  "cont_2.5min"= list(type="continuous", duration=2.5*60),
  "cont_1min"  = list(type="continuous", duration=60),
  "cont_30s"   = list(type="continuous", duration=30),
  
  "int_15min_3x5min"   = list(type="intermittent", n_seg=3,  seg_dur=5*60),
  "int_15min_6x2.5min" = list(type="intermittent", n_seg=6,  seg_dur=2.5*60),
  "int_15min_15x1min"  = list(type="intermittent", n_seg=15, seg_dur=60),
  "int_15min_30x30s"   = list(type="intermittent", n_seg=30, seg_dur=30),
  
  "int_10min_2x5min"   = list(type="intermittent", n_seg=2,  seg_dur=5*60),
  "int_10min_4x2.5min" = list(type="intermittent", n_seg=4,  seg_dur=2.5*60),
  "int_10min_10x1min"  = list(type="intermittent", n_seg=10, seg_dur=60),
  "int_10min_20x30s"   = list(type="intermittent", n_seg=20, seg_dur=30),
  
  "int_5min_2x2.5min"  = list(type="intermittent", n_seg=2,  seg_dur=2.5*60),
  "int_5min_5x1min"    = list(type="intermittent", n_seg=5,  seg_dur=60),
  "int_5min_10x30s"    = list(type="intermittent", n_seg=10, seg_dur=30),
  
  "int_2.5min_5x30s"   = list(type="intermittent", n_seg=5,  seg_dur=30),
  "int_1min_2x30s"     = list(type="intermittent", n_seg=2,  seg_dur=30)
)

if (file.exists(error_log_file)) file.remove(error_log_file)
cat("Error Log - Start Time:", format(Sys.time()), "\n\n", file = error_log_file)

continuous_sampling <- function(file_data, duration) {
  total_duration <- 1800
  if (nrow(file_data) == 0) return(list(richness=0, sampled_data=NULL))
  start_time <- runif(1, 0, total_duration - duration)
  end_time <- start_time + duration
  sampled_data <- file_data[file_data$`File Offset (s)` >= start_time & file_data$`File Offset (s)` <= end_time]
  richness <- length(unique(sampled_data$latin))
  list(richness=richness, sampled_data=sampled_data)
}

intermittent_sampling <- function(file_data, n_seg, seg_dur) {
  tryCatch({
    total_duration <- 1800
    if (n_seg * seg_dur > total_duration) n_seg <- floor(total_duration / seg_dur)
    
    available_intervals <- list(c(0, total_duration - seg_dur))
    segments <- numeric(n_seg)
    
    for (i in seq_len(n_seg)) {
      if(length(available_intervals) == 0) break
      idx <- sample(seq_along(available_intervals), 1)
      interval <- available_intervals[[idx]]
      if(interval[1] >= interval[2]) next
      start_time <- runif(1, interval[1], interval[2])
      segments[i] <- start_time
      end_time <- start_time + seg_dur
      
      new_intervals <- list()
      for (intv in available_intervals) {
        if (!is.na(intv[1]) && intv[1] < start_time) new_intervals <- append(new_intervals, list(c(intv[1], start_time - 1e-6)))
        if (!is.na(intv[2]) && intv[2] > end_time)   new_intervals <- append(new_intervals, list(c(end_time + 1e-6, intv[2])))
      }
      available_intervals <- new_intervals
    }
    
    sampled_data <- rbindlist(lapply(segments, function(x) {
      file_data[file_data$`File Offset (s)` >= x & file_data$`File Offset (s)` <= (x + seg_dur)]
    }))
    richness <- length(unique(sampled_data$latin))
    list(richness=richness, sampled_data=sampled_data)
    
  }, error=function(e){
    cat("Intermittent_sampling Error:", conditionMessage(e), "\n", file=error_log_file, append=TRUE)
    list(richness=NA, sampled_data=NULL)
  })
}

segmented_random_sampling <- function(file_data, n_seg, seg_dur) {
  tryCatch({
    total_duration <- 1800  
    n_total_seg <- floor(total_duration / seg_dur)
    segment_starts <- seq(0, by=seg_dur, length.out=n_total_seg)
    
    if (n_seg > n_total_seg) n_seg <- n_total_seg
    
    sampled_starts <- sample(segment_starts, n_seg, replace=FALSE)
    
    sampled_data <- rbindlist(lapply(sampled_starts, function(x) {
      file_data[file_data$`File Offset (s)` >= x & file_data$`File Offset (s)` < (x + seg_dur)]
    }))
    
    richness <- length(unique(sampled_data$latin))
    list(richness=richness, sampled_data=sampled_data)
    
  }, error=function(e){
    cat("Segmented_random_sampling Error:", conditionMessage(e), "\n", file=error_log_file, append=TRUE)
    list(richness=NA, sampled_data=NULL)
  })
}

Data <- as.data.table(Data)  
file_list <- split(Data, Data$`Begin File`)
file_names <- names(file_list)

total_tasks <- length(sampling_schemes) * n_replicates
pb <- progress_bar$new(format="Processing... [:bar] :percent | :current/:total | Remaining time: :eta",
                       total=total_tasks, width=80)

final_results <- list()
final_rare_results <- list()

for (scheme_name in names(sampling_schemes)) {
  scheme <- sampling_schemes[[scheme_name]]
  
  for (replicate_idx in 1:n_replicates) {
    all_species <- character(0)
    rare_species <- character(0)
    
    for (file_data in file_list) {
      result <- if (scheme$type == "continuous") {
        continuous_sampling(file_data, scheme$duration)
      } else {
        intermittent_sampling(file_data, scheme$n_seg, scheme$seg_dur)
      }
      if (!is.null(result$sampled_data)) {
        new_species <- unique(result$sampled_data$latin)
        all_species <- union(all_species, new_species)
        rare_species <- union(rare_species, intersect(new_species, rare_species_list))
      }
    }
    
    final_results[[scheme_name]] <- c(final_results[[scheme_name]], length(all_species))
    final_rare_results[[scheme_name]] <- c(final_rare_results[[scheme_name]], length(rare_species))
    
    pb$tick()
  }
}

write_xlsx(as.data.frame(final_results), path=output_excel)
write_xlsx(as.data.frame(final_rare_results), path=rare_output_excel)

#Generate the species accumulation file(Across-file subsampling)=========
library(dplyr)
library(purrr)
library(readxl)
library(writexl)
library(progress)
library(data.table) 

set.seed(123)
n_replicates <- 100
total_duration <- 1800  
error_log_file <- "error_log.txt"

Data <- read_excel("D:/Desktop/Papers/Data.xlsx", sheet = "B")
file_names <- unique(Data$`Begin File`)
n_files <- length(file_names)

sampling_schemes <- list(
  "cont_15min" = list(type = "continuous", duration = 15*60),
  "cont_10min" = list(type = "continuous", duration = 10*60),
  "cont_5min" = list(type = "continuous", duration = 5*60),
  "cont_2.5min" = list(type = "continuous", duration = 2.5*60),
  "cont_1min" = list(type = "continuous", duration = 60),
  "cont_30s" = list(type = "continuous", duration = 30),
  "int_15min_3x5min" = list(type = "intermittent", n_seg = 3, seg_dur = 5*60),
  "int_15min_6x2.5min" = list(type = "intermittent", n_seg = 6, seg_dur = 2.5*60),
  "int_15min_15x1min" = list(type = "intermittent", n_seg = 15, seg_dur = 60),
  "int_15min_30x30s" = list(type = "intermittent", n_seg = 30, seg_dur = 30),
  "int_10min_2x5min" = list(type = "intermittent", n_seg = 2, seg_dur = 5*60),
  "int_10min_4x2.5min" = list(type = "intermittent", n_seg = 4, seg_dur = 2.5*60),
  "int_10min_10x1min" = list(type = "intermittent", n_seg = 10, seg_dur = 60),
  "int_10min_20x30s" = list(type = "intermittent", n_seg = 20, seg_dur = 30),
  "int_5min_2x2.5min" = list(type = "intermittent", n_seg = 2, seg_dur = 2.5*60),
  "int_5min_5x1min" = list(type = "intermittent", n_seg = 5, seg_dur = 60),
  "int_5min_10x30s" = list(type = "intermittent", n_seg = 10, seg_dur = 30),
  "int_2.5min_5x30s" = list(type = "intermittent", n_seg = 5, seg_dur = 30),
  "int_1min_2x30s" = list(type = "intermittent", n_seg = 2, seg_dur = 30)
)

continuous_sampling <- function(file_data, duration) {
  tryCatch({
    if(nrow(file_data) == 0) return(list(richness = 0, sampled_data = NULL, segments = NA_character_))
    start_time <- runif(1, 0, total_duration - duration)
    end_time <- start_time + duration
    sampled_data <- file_data %>% filter(`File Offset (s)` >= start_time & `File Offset (s)` <= end_time)
    segments <- paste0(round(start_time,1), "-", round(end_time,1))
    list(richness = length(unique(sampled_data$latin)), sampled_data = sampled_data, segments = segments)
  }, error = function(e) {
    cat("Continuous_sampling Error:", conditionMessage(e), "\n", file = error_log_file, append = TRUE)
    list(richness = NA, sampled_data = NULL, segments = NA_character_)
  })
}

intermittent_sampling <- function(file_data, n_seg, seg_dur, total_duration = 1800) {
  tryCatch({
    if(nrow(file_data) == 0) return(list(richness = 0, sampled_data = NULL, segments = NA_character_))
    if(n_seg <= 0 || seg_dur <= 0) return(list(richness = NA, sampled_data = NULL, segments = NA_character_))
    if(n_seg * seg_dur > total_duration) return(list(richness = NA, sampled_data = NULL, segments = NA_character_))
    
    free_len <- total_duration - n_seg * seg_dur
    y <- sort(runif(n_seg, 0, free_len))
    starts <- y + (0:(n_seg - 1)) * seg_dur
    ends <- starts + seg_dur
    
    sampled_data <- purrr::map_dfr(
      seq_along(starts),
      ~ dplyr::filter(file_data, `File Offset (s)` >= starts[.x], `File Offset (s)` < ends[.x])
    )
    
    segments <- paste0(round(starts,1), "-", round(ends,1), collapse = ", ")
    richness <- length(unique(sampled_data$latin))
    
    list(richness = richness, sampled_data = sampled_data, segments = segments)
    
  }, error = function(e) {
    cat("Intermittent_sampling Error:", conditionMessage(e), "\n", file = error_log_file, append = TRUE)
    list(richness = NA, sampled_data = NULL, segments = NA_character_)
  })
}

for(scheme_name in names(sampling_schemes)) {
  scheme <- sampling_schemes[[scheme_name]]
  replicate_accum <- vector("list", n_replicates)
  
  pb <- progress::progress_bar$new(
    format = "[:bar] :current/:total (:percent) | Method: :method",
    total = n_replicates, clear = FALSE, width = 80
  )
  
  for(replicate in 1:n_replicates) {
    cumulative_species <- character(0)
    cum_species_counts <- numeric(n_files)
    segment_list <- character(n_files)
    
    file_names_shuffled <- sample(file_names)
    
    for(i in seq_along(file_names_shuffled)) {
      file <- file_names_shuffled[i]
      file_data <- Data %>% filter(`Begin File` == file)
      
      if(scheme$type == "continuous") {
        result <- continuous_sampling(file_data, scheme$duration)
      } else {
        result <- intermittent_sampling(file_data, scheme$n_seg, scheme$seg_dur)
      }
      
      if(!is.null(result$sampled_data)) {
        new_species <- unique(result$sampled_data$latin)
        cumulative_species <- union(cumulative_species, new_species)
      }
      
      cum_species_counts[i] <- length(cumulative_species)
      segment_list[i] <- result$segments
    }
    
    replicate_accum[[replicate]] <- list(cum_species_counts = cum_species_counts,
                                         segments = segment_list)
    pb$tick(tokens = list(method = scheme_name))
  }
  
  accum_df <- purrr::map_dfr(1:n_replicates, function(r) {
    data.frame(
      method = scheme_name,
      replicate = r,
      file_index = 1:n_files,
      cum_species = replicate_accum[[r]]$cum_species_counts,
      segments = replicate_accum[[r]]$segments
    )
  })
  
  file_name <- paste0("cumulative_species_", scheme_name, ".xlsx")
  writexl::write_xlsx(accum_df, path = file_name)
}

#Subsampling richness assessment Tweedie GLMM=====================================
library(glmmTMB)
library(DHARMa)
library(readxl)

## Paths 
dat_path  <- "D:/Desktop/Papers/SingleSampling.xlsx"
dat_sheet <- "Sheet1"
out_dir   <- "model_outputs"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

to_num <- function(x){
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  x <- as.character(x)
  x2 <- suppressWarnings(as.numeric(x))
  if (any(is.na(x2) & !is.na(x))) {
    x <- gsub(",", ".", x)
    x <- gsub("[^0-9.+-eE]", "", x)
    x2 <- suppressWarnings(as.numeric(x))
  }
  x2
}

df_raw <- as.data.frame(read_excel(dat_path, sheet = dat_sheet))
need_cols <- c("mean","segnumber","duration","richness","Begin_File","machine")
miss <- setdiff(need_cols, names(df_raw))
if (length(miss)>0) stop("Missing columns: ", paste(miss, collapse=", "))

df <- df_raw[, need_cols]
df$Begin_File <- factor(df$Begin_File)
df$machine    <- factor(df$machine)
df$mean       <- to_num(df$mean)
df$segnumber  <- to_num(df$segnumber)
df$duration   <- to_num(df$duration)
df$richness   <- to_num(df$richness)

ok <- is.finite(df$mean) & is.finite(df$segnumber) &
  is.finite(df$duration) & is.finite(df$richness)
df <- df[ok, , drop = FALSE]
if (any(df$mean < 0, na.rm = TRUE)) stop("mean There are negative values, Gamma/Tweedie Not applicable")

## Models 
eps <- 1e-6
control_long <- glmmTMBControl(optCtrl = list(iter.max = 1e4, eval.max = 1e4))

# Tweedie (primary)
model_tw <- glmmTMB(
  mean ~ segnumber * duration + richness +
    (1 | Begin_File) + (1 | machine),
  data    = df,
  family  = tweedie(link = "log"),
  control = control_long
)

# Gamma (sensitivity)
model_gm <- glmmTMB(
  mean + eps ~ segnumber * duration + richness +
    (1 | Begin_File) + (1 | machine),
  data    = df,
  family  = Gamma(link = "log"),
  control = control_long
)

cat("\n==== Model summaries ====\n")
print(summary(model_tw))
print(summary(model_gm))

## Information criteria
ic_tab <- data.frame(
  Model = c("Tweedie-log","Gamma-log"),
  AIC   = c(AIC(model_tw), AIC(model_gm)),
  BIC   = c(BIC(model_tw), BIC(model_gm)),
  N     = nrow(df)
)
write.csv(ic_tab, file.path(out_dir, "TableSz_IC_overview.csv"), row.names = FALSE)
cat("\n==== IC overview ====\n"); print(ic_tab)
cat(sprintf("\nΔAIC (TW - GM) = %.1f; ΔBIC = %.1f\n",
            AIC(model_tw)-AIC(model_gm), BIC(model_tw)-BIC(model_gm)))

#Subsampling richness assessment Tweedie GLMM Figure========================
library(ggplot2)
library(dplyr)

plot_glmm_3lines_discrete_tweedie <- function(model, data, xvar, colorvar, facetvar, xpoints = 100) {
  data[[xvar]]     <- as.numeric(data[[xvar]])
  data[[colorvar]] <- as.numeric(data[[colorvar]])
  data[[facetvar]] <- as.numeric(data[[facetvar]])
  
  x_seq <- seq(min(data[[xvar]], na.rm = TRUE),
               max(data[[xvar]], na.rm = TRUE),
               length.out = xpoints)
  
  color_levels <- as.numeric(quantile(data[[colorvar]], probs = c(0.25, 0.5, 0.75), na.rm = TRUE))
  
  facet_levels <- sort(unique(data[[facetvar]]))
  
  pred_data <- expand.grid(
    x = x_seq,
    color_val = color_levels,
    facet_val = facet_levels
  )
  colnames(pred_data) <- c(xvar, colorvar, facetvar)
  
  pred_data$pred <- predict(model, newdata = pred_data, re.form = NA, type = "response")
  
  pred_data[[colorvar]] <- factor(pred_data[[colorvar]],
                                  levels = color_levels,
                                  labels = c("25th", "50th", "75th"))
  
  p <- ggplot(pred_data, aes_string(x = xvar, y = "pred", color = colorvar)) +
    geom_line(linewidth = 1.2) +
    facet_wrap(as.formula(paste("~", facetvar)), scales = "free_y", labeller = label_both) +
    scale_color_brewer(palette = "Set1") +
    labs(
      x = xvar,
      y = "Predicted mean richness",
      color = paste0(colorvar, " quantiles")
    ) +
    theme_minimal(base_size = 12) 
  
  return(p)
}

my_plot1 <- plot_glmm_3lines_discrete_tweedie(
  model    = model_tw, 
  data     = df,
  xvar     = "duration",
  colorvar = "richness",
  facetvar = "segnumber"
)
my_plot2 <- plot_glmm_3lines_discrete_tweedie(
  model    = model_tw, 
  data     = df,
  xvar     = "segnumber",
  colorvar = "richness",
  facetvar = "duration"
)
my_plot1
my_plot2
#Subsampling richness assessment Gamma GLMM================================
library(lme4) 
library(emmeans) 
library(car) 
library(MASS)
library(glmmTMB)
library(readxl)

SingleSampling <- read_excel("D:/Desktop/Papers/SingleSampling.xlsx", sheet = "Sheet1")

df <- SingleSampling
df$machine <- factor(df$machine)
df$Begin_File <- factor(df$Begin_File)
df$mean <- as.numeric(df$mean)
df$segnumber <- as.numeric(df$segnumber)
df$duration <- as.numeric(df$duration)
df$richness <- as.numeric(df$richness)

#model
model_gamma <- glmmTMB(
  mean + 1e-6 ~ segnumber * duration + richness  +(1 | Begin_File)+(1 | machine),
  data = df,
  family = Gamma(link = "log")
)
summary(model_gamma)
#Subsampling richness assessment Gamma GLMM Figure============================
library(ggplot2)
library(dplyr)

plot_glmm_3lines_discrete <- function(model, data, xvar, colorvar, facetvar, xpoints = 100) {
  
  data[[xvar]] <- as.numeric(data[[xvar]])
  data[[colorvar]] <- as.numeric(data[[colorvar]])
  data[[facetvar]] <- as.numeric(data[[facetvar]])
  
  x_seq <- seq(min(data[[xvar]], na.rm = TRUE),
               max(data[[xvar]], na.rm = TRUE),
               length.out = xpoints)

  color_levels <- quantile(data[[colorvar]], probs = c(0.25, 0.5, 0.75))
  
  facet_levels <- sort(unique(data[[facetvar]]))
  
  pred_data <- expand.grid(
    x = x_seq,
    color_val = color_levels,
    facet_val = facet_levels
  )
  
  colnames(pred_data) <- c(xvar, colorvar, facetvar)
  
  pred_data$pred <- predict(model, newdata = pred_data, re.form = NA, type = "response")
  
  pred_data[[colorvar]] <- factor(pred_data[[colorvar]])
  
  p <- ggplot(pred_data, aes_string(x = xvar, y = "pred", color = colorvar)) +
    geom_line(size = 1.2) +
    facet_wrap(as.formula(paste("~", facetvar)), scales = "free_y", labeller = label_both) +
    scale_color_brewer(palette = "Set1") + 
    labs(x = xvar,
         y = "Predicted Mean",
         color = colorvar) +
    theme_minimal()
  
  return(p)
}


my_plot1 <- plot_glmm_3lines_discrete(
  model = model_gamma,
  data = df,
  xvar = "segnumber",
  colorvar = "richness",
  facetvar = "duration"
)
my_plot1
my_plot2 <- plot_glmm_3lines_discrete(
  model = model_gamma,
  data = df,
  xvar = "duration",
  colorvar = "richness",
  facetvar = "segnumber"
)
my_plot2
#Generate subsampling efficiency assessment data=======================
library(dplyr)
library(readxl)
library(writexl)

data <- read_excel("D:/Desktop/Papers/Cumulative_species_All.xlsx")

target_species_list <- c(59*0.5, 59*0.55, 59*0.6, 59*0.65, 59*0.7, 59*0.75, 59*0.8, 59*0.85, 59*0.90, 59*0.95, 59) 
summary_data <- data.frame()

for (target_species in target_species_list) {
  
  summary_for_target <- data %>%
    group_by(scheme, replicate) %>%
    summarise(reached_target = ifelse(max(cum_species) >= target_species, 1, 0), .groups = 'drop') %>%
    group_by(scheme) %>%
    summarise(target_reached_count = sum(reached_target), .groups = 'drop') %>%
    mutate(target_species = target_species)  # 添加目标丰富度列
  
  summary_data <- bind_rows(summary_data, summary_for_target)
}

write_xlsx(summary_data, "D:/Desktop/Summary_Data_with_Target_Counts.xlsx")

library(dplyr)
library(readxl)
library(writexl)

data <- read_excel("D:/Desktop/Papers/Cumulative_species_All.xlsx")

target_species_list <- c(59*0.5, 59*0.55, 59*0.6, 59*0.65, 59*0.7, 59*0.75, 59*0.8, 59*0.85, 59*0.90, 59*0.95, 59)  

filtered_data_all_targets <- data.frame()

for (target_species in target_species_list) {
  
  filtered_data <- data %>%
    group_by(scheme, replicate) %>%
    filter(cum_species >= target_species) %>%
    slice_min(file_index, n = 1) %>%  
    ungroup() %>%
    mutate(target_species = target_species)  
  
  filtered_data_all_targets <- bind_rows(filtered_data_all_targets, filtered_data)
}

write_xlsx(filtered_data_all_targets, "D:/Desktop/Filtered_Data_with_Target_Species.xlsx")

head(filtered_data_all_targets)
#Subsampling efficiency assessment GLM==========================
library(dplyr)
library(readxl)
library(writexl)
library(car)

data_filtered <- read_excel("D:/Desktop/Papers/Dabiaoshijian.xlsx")  
summary_data <- read_excel("D:/Desktop/Papers/Dabiaocishu.xlsx")  

logistic_model <- glm(cbind(target_reached_count, 100 - target_reached_count) ~ 
                        segnumber + duration + target_species + 
                        segnumber * duration + segnumber * target_species + duration * target_species, 
                      data = summary_data, 
                      family = binomial(link = "logit"))

summary(logistic_model)

cat("\n--- Odds Ratios (Exp of coefficients) ---\n")
exp_coefficients <- exp(coef(logistic_model))
print(exp_coefficients)


gamma_agg_data <- data_filtered %>%
  group_by(segnumber, duration, target_species) %>%
  summarize(mean_time = mean(total_time, na.rm = TRUE), .groups = 'drop')


gamma_model <- glm(mean_time ~ 
                     segnumber + duration + target_species + 
                     segnumber * duration + segnumber * target_species + duration * target_species, 
                   data = gamma_agg_data, 
                   family = Gamma(link = "log"))

summary(gamma_model)

cat("\n--- Gamma Model Percentage Change (%) ---\n")
gamma_exp_coefficients <- exp(coef(gamma_model)) 
gamma_percentage_change <- (gamma_exp_coefficients - 1) * 100
print(gamma_percentage_change)


cat("\nBinomial model AIC:", AIC(logistic_model), "\n")
cat("Gamma model AIC:", AIC(gamma_model), "\n")


par(mfrow = c(1, 2)) 
plot(residuals(logistic_model), main="Binomial Model Residuals", ylab="Residuals", xlab="Index")
plot(residuals(gamma_model), main="Gamma Model Residuals", ylab="Residuals", xlab="Index")
par(mfrow = c(1, 1)) 
#Subsampling efficiency assessment GLM Figure====================================
library(dplyr)
library(readxl)
library(writexl)
library(betareg)
library(car)
library(ggplot2)
library(patchwork)

data_filtered <- read_excel("D:/Desktop/Papers/Dabiaoshijian.xlsx")  
summary_data <- read_excel("D:/Desktop/Papers/Dabiaocishu.xlsx")  

logistic_model <- glm(cbind(target_reached_count, 100 - target_reached_count) ~ segnumber + duration + target_species + 
                        segnumber * duration + segnumber * target_species + duration * target_species, 
                      data = summary_data, 
                      family = binomial(link = "logit"))

gamma_agg_data <- data_filtered %>%
  group_by(segnumber, duration, target_species) %>%
  summarize(mean_time = mean(total_time, na.rm = TRUE), .groups = 'drop')


gamma_model <- glm(mean_time ~ segnumber + duration + target_species + 
                     segnumber * duration + segnumber * target_species + duration * target_species, 
                   data = gamma_agg_data, 
                   family = Gamma(link = "log"))

target_richness_values <- c(29.4, 35.4, 41.3, 47.2, 53.1)


logistic_predictions <- data.frame()
for (target_richness in target_richness_values) {
  pred_data <- expand.grid(
    segnumber = unique(summary_data$segnumber),
    duration = unique(summary_data$duration),
    target_species = target_richness
  )
  pred_data$predicted_target_reached_prob <- predict(logistic_model, newdata = pred_data, type = "response")
  pred_data$target_species <- target_richness
  logistic_predictions <- rbind(logistic_predictions, pred_data)
}

gamma_predictions <- data.frame()
for (target_richness in target_richness_values) {
  pred_data <- expand.grid(
    segnumber = unique(gamma_agg_data$segnumber),
    duration = unique(gamma_agg_data$duration),
    target_species = target_richness
  )

  pred_data$predicted_total_time <- predict(gamma_model, newdata = pred_data, type = "response")
  pred_data$target_species <- target_richness
  gamma_predictions <- rbind(gamma_predictions, pred_data)
}



plot1 <- ggplot(logistic_predictions, aes(x = segnumber, y = predicted_target_reached_prob)) +
  geom_smooth(method = "gam", size = 1.2, aes(color = factor(target_species), fill = factor(target_species)), se = TRUE) +  
  facet_wrap(~ target_species, scales = "fixed", ncol = 5, labeller = label_both) +  
  labs(x = "Segnumber count", y = "Predicted probability of reaching target richness") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = "none",  
        panel.grid = element_blank(),  
        panel.border = element_rect(color = "black", fill = NA, size = 0.5)) +  
  scale_color_manual(values = rep("#D77071", length(target_richness_values))) +  
  scale_fill_manual(values = rep(scales::alpha("#D77071", 0.4), length(target_richness_values))) 
plot1
ggsave("plot1.pdf",plot1,width = 16,height = 8, units = "cm",dpi = 1000)

plot2 <- ggplot(gamma_predictions, aes(x = duration, y = predicted_total_time)) +
  geom_smooth(method = "glm", size = 1.2, aes(color = factor(target_species), fill = factor(target_species)), se = TRUE) +  
  facet_wrap(~ target_species, scales = "fixed", ncol = 5, labeller = label_both) +  
  labs(x = "Total subsampling duration (min)", y = "Predicted time to reach target richness") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = "none", 
        panel.grid = element_blank(),  
        panel.border = element_rect(color = "black", fill = NA, size = 0.5)) +  
  scale_color_manual(values = rep("#6888F5", length(target_richness_values))) + 
  scale_fill_manual(values = rep(scales::alpha("#6888F5", 0.4), length(target_richness_values)))  
plot2
ggsave("plot2.pdf",plot2,width = 16,height = 8, units = "cm",dpi = 1000)

plot3 <- ggplot(logistic_predictions, aes(x = duration, y = predicted_target_reached_prob)) +
  geom_smooth(method = "glm", size = 1.2, aes(color = factor(target_species), fill = factor(target_species)), se = TRUE) +  
  facet_wrap(~ target_species, scales = "fixed", ncol = 5, labeller = label_both) +  
  labs(x = "Total subsampling duration (min)", y = "Predicted probability of reaching target richness") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = "none",  
        panel.grid = element_blank(), 
        panel.border = element_rect(color = "black", fill = NA, size = 0.5)) +  
  scale_color_manual(values = rep("#6888F5", length(target_richness_values))) + 
  scale_fill_manual(values = rep(scales::alpha("#6888F5", 0.4), length(target_richness_values)))  
ggsave("plot3.pdf",plot3,width = 16,height = 8, units = "cm",dpi = 1000)
plot3

plot4 <- ggplot(gamma_predictions, aes(x = segnumber, y = predicted_total_time)) +
  geom_smooth(method = "gam", size = 1.2, aes(color = factor(target_species), fill = factor(target_species)), se = TRUE) +  
  facet_wrap(~ target_species, scales = "fixed", ncol = 5, labeller = label_both) +  
  labs(x = "Segnumber count", y = "Predicted time to reach target richness") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = "none",  
        panel.grid = element_blank(),  
        panel.border = element_rect(color = "black", fill = NA, size = 0.5)) +  
  scale_color_manual(values = rep("#D77071", length(target_richness_values))) +  
  scale_fill_manual(values = rep(scales::alpha("#D77071", 0.4), length(target_richness_values)))  
plot4
ggsave("plot4.pdf",plot4,width = 16,height = 8, units = "cm",dpi = 1000)
#Kaplan-Meier curve=============================================
library(readxl)
library(dplyr)
library(survival)
library(survminer)

dat <- read_excel("D:/Desktop/Papers/Cumulative_species_All.xlsx")
colnames(dat) <- trimws(colnames(dat))


target <- 0.8 * 59 #change 0.8 to 0.7,0.6, 0.5, 0.9 and 1.0 for different subplot


results <- dat %>%
  arrange(scheme, replicate, total_time) %>%
  group_by(scheme, duration, segnumber, replicate) %>%
  summarise(
    time_to_reach = {
      hit_idx <- which(cum_species >= target)
      if (length(hit_idx) > 0) total_time[min(hit_idx)] else max(total_time, na.rm = TRUE)
    },
    event = as.integer(any(cum_species >= target)),
    .groups = "drop"
  )




cox_model <- coxph(Surv(time_to_reach, event) ~ duration + segnumber, data = results)
print("Cox proportional hazards model results")
summary(cox_model)


km_duration <- survfit(Surv(time_to_reach, event) ~ duration, data = results)


logrank_duration <- survdiff(Surv(time_to_reach, event) ~ duration, data = results)
print("Log-rank test results(grouped by TSD):")
print(logrank_duration)

pairwise_duration <- pairwise_survdiff(Surv(time_to_reach, event) ~ duration, data = results, p.adjust.method = "bonferroni")
print("Pairwise log-rank test results(grouped by TSD):")
print(pairwise_duration)

palette_duration <- c("#45546A", "#4770B5", "#71AD48", "#A3A3A3","#ED7D31","#FBBE0A")
ggsurvplot(km_duration, 
           data = results,
           fun = "event",
           xlab = "Cumulative subsampling time",
           ylab = "Probability of reaching target richness",
           legend.title = "TSD",
           risk.table = FALSE,
           ggtheme = theme_minimal(),
           palette = palette_duration,
           legend = "none",
           conf.int = FALSE)  
ggsave("duration50.pdf",width = 12, height = 9, units = "cm", dpi = 1000)
ggsave("duration60.pdf",width = 12, height = 9, units = "cm", dpi = 1000)
ggsave("duration70.pdf",width = 12, height = 9, units = "cm", dpi = 1000)
ggsave("duration80.pdf",width = 12, height = 9, units = "cm", dpi = 1000)
ggsave("duration90.pdf",width = 12, height = 9, units = "cm", dpi = 1000)
ggsave("duration100.pdf",width = 12, height = 9, units = "cm", dpi = 1000)


km_segnumber <- survfit(Surv(time_to_reach, event) ~ segnumber, data = results)

logrank_segnumber <- survdiff(Surv(time_to_reach, event) ~ segnumber, data = results)
print("Log-rank test result (ground by SC):")
print(logrank_segnumber)

palette_segnumber <- c("#40B0A6", "#6D8EF7", "#6E579A", "#A38E89", "#A5C8DD", "#CD5582", "#E1BE6A", "#DCCB59", "#E89A7A", "#EC6B2D") 
ggsurvplot(km_segnumber, 
           data = results,
           fun = "event",
           title = "Cumulative Probability by Segnumber",
           xlab = "Cumulative subsampling time",
           ylab = "Probability of reaching target richness",
           legend.title = "TSD",
           risk.table = FALSE,
           risk.table.height = 0.25,
           ggtheme = theme_minimal(),
           palette = palette_segnumber,
           legend = "right")  
ggsave("segnumberlegend.pdf",width = 16, height = 10, units = "cm", dpi = 1000)


specific_duration <- 1
filtered_results <- results %>% filter(duration == specific_duration)
specific_duration <- 2.5
filtered_results <- results %>% filter(duration == specific_duration)
specific_duration <- 5
filtered_results <- results %>% filter(duration == specific_duration)
specific_duration <- 10
filtered_results <- results %>% filter(duration == specific_duration)
specific_duration <- 15
filtered_results <- results %>% filter(duration == specific_duration)

km_segnumber_filtered <- survfit(Surv(time_to_reach, event) ~ segnumber, data = filtered_results)

logrank_segnumber_filtered <- survdiff(Surv(time_to_reach, event) ~ segnumber, data = filtered_results) 
print("Log-rank test results (for a specific TSD, grouped by SC):")
print(logrank_segnumber_filtered)
pairwise_segnumber <- pairwise_survdiff(Surv(time_to_reach, event) ~ segnumber, data = filtered_results, p.adjust.method = "bonferroni")
print("Pairwise log-rank test result (ground by SC):")
print(pairwise_segnumber)

palette_segnumber_filtered <- c("#40B0A6", "#6E579A", "#CD5582", "#DCB559","#EC6B2D") #15
palette_segnumber_filtered <- c("#40B0A6", "#6D8EF7", "#A38E89", "#E1BE6A","#E89A7A") #10
palette_segnumber_filtered <- c("#40B0A6", "#6D8EF7", "#A5C8DD","#E1BE6A") #5
palette_segnumber_filtered <- c("#40B0A6", "#A5C8DD") #2.5
palette_segnumber_filtered <- c("#40B0A6", "#6D8EF7") #1

ggsurvplot(km_segnumber_filtered, 
           data = filtered_results,
           fun = "event",
           xlab = "Cumulative subsampling time",
           ylab = "Probability of reaching target richness",
           legend.title = "SC",
           risk.table = FALSE,
           ggtheme = theme_minimal(),
           palette = palette_segnumber_filtered,
           legend = "none",
           conf.int = FALSE)
#Pareto front===========================
library(ggplot2)
library(dplyr)
library(scales)
library(readxl)
library(ggrepel) 
library(openxlsx) 

sampling_data <- read_excel("D:/Desktop/Papers/Paleituo.xlsx", sheet = "90%") #change sheet to 50%,60%,70%,80%,90% to get different subplot

calculate_pareto_front <- function(points) {
  is_pareto <- logical(nrow(points))
  
  for(i in 1:nrow(points)) {
    dominated <- FALSE
    for(j in 1:nrow(points)) {
      if(i != j) {
        if(points[j, 1] <= points[i, 1] && points[j, 2] <= points[i, 2] &&
           (points[j, 1] < points[i, 1] || points[j, 2] < points[i, 2])) {
          dominated <- TRUE
          break
        }
      }
    }
    is_pareto[i] <- !dominated
  }
  
  return(which(is_pareto))
}

objective_matrix_1 <- as.matrix(sampling_data[, c("time", "cv")])
pareto_indices_1 <- calculate_pareto_front(objective_matrix_1)
pareto_plans_1 <- sampling_data[pareto_indices_1, ]

sampling_data$point_type <- ifelse(1:nrow(sampling_data) %in% pareto_indices_1, 
                                   "Pareto Front", "All scheme")

print("The first two-dimensional Pareto frontier (CV vs Time):")
print(pareto_plans_1[order(pareto_plans_1$time), ])

p1 <- ggplot(sampling_data, aes(x = time, y = cv)) +
  geom_point(aes(color = point_type, size = point_type), alpha = 0.7) +
  geom_text_repel(
    aes(label = sampling_plan, color = point_type),
    size = 3.2,
    fontface = "bold",
    box.padding = 0.35,
    point.padding = 0.3,
    segment.color = 'grey50',
    segment.size = 0.3,
    max.overlaps = 50
  ) +
  geom_line(data = pareto_plans_1[order(pareto_plans_1$time), ], 
            aes(x = time, y = cv), 
            color = "#6A8078", linetype = "dashed", size = 1.2) +
  scale_color_manual(
    name = "Scheme type",
    values = c("All scheme" = "#9D9D9D", "Pareto frontier" = "#2B5863")
  ) +
  scale_size_manual(
    name = "Scheme type",
    values = c("All scheme" = 2.5, "Pareto frontier" = 4.5)
  ) +
  labs(
    x = "Time-consuming", 
    y = "CV"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10),
    axis.title = element_text(face = "bold", size = 12),
    axis.text = element_text(size = 10),
    panel.grid.minor = element_blank()
  ) +
  guides(size = "none")  
ggsave("Paleituo1-90.pdf",p1,width = 16,height = 16, units = "cm",dpi = 1000)

print(p1)


sampling_data <- sampling_data %>%
  mutate(
    time_rank = rank(time),    
    cv_rank = rank(cv),          
    total_rank = time_rank + cv_rank 
  ) %>%
  arrange(total_rank)

print("The scheme of ranking by comprehensive score:")
print(sampling_data[, c("sampling_plan", "time", "cv", "target_count", "time_rank", "cv_rank", "total_rank")])


calculate_pareto_front_mixed <- function(points) {
  is_pareto <- logical(nrow(points))
  
  for(i in 1:nrow(points)) {
    dominated <- FALSE
    for(j in 1:nrow(points)) {
      if(i != j) {
        rank_better_or_equal <- points[j, 1] <= points[i, 1]
        target_better_or_equal <- points[j, 2] >= points[i, 2]
        
        rank_strictly_better <- points[j, 1] < points[i, 1]
        target_strictly_better <- points[j, 2] > points[i, 2]
        
        if(rank_better_or_equal && target_better_or_equal &&
           (rank_strictly_better || target_strictly_better)) {
          dominated = TRUE
          break
        }
      }
    }
    is_pareto[i] = !dominated
  }
  
  return(which(is_pareto))
}

objective_matrix_2 <- as.matrix(sampling_data[, c("total_rank", "target_count")])
pareto_indices_2 <- calculate_pareto_front_mixed(objective_matrix_2)
pareto_plans_2 <- sampling_data[pareto_indices_2, ]

sampling_data$point_type_2 <- ifelse(1:nrow(sampling_data) %in% pareto_indices_2, 
                                     "Pareto frontier", "All scheme")

print("The second two-dimensional Pareto frontier (Ranking vs Target_count):")
print(pareto_plans_2[order(pareto_plans_2$total_rank), ])

p2 <- ggplot(sampling_data, aes(x = total_rank, y = target_count)) +
  geom_point(aes(color = point_type_2, size = point_type_2), alpha = 0.7) +
  geom_text_repel(
    aes(label = sampling_plan, color = point_type_2),
    size = 3.2,
    fontface = "bold",
    box.padding = 0.35,
    point.padding = 0.3,
    segment.color = 'grey50',
    segment.size = 0.3,
    max.overlaps = 50
  ) +
  geom_line(data = pareto_plans_2[order(pareto_plans_2$total_rank), ], 
            aes(x = total_rank, y = target_count), 
            color = "#6A8078", linetype = "dashed", size = 1.2) +
  scale_color_manual(
    name = "Scheme type",
    values = c("All scheme" = "#9D9D9D", "Pareto Frontier" = "#2B5863")
  ) +
  scale_size_manual(
    name = "Scheme type",
    values = c("All scheme" = 2.5, "Pareto Frontier" = 4.5)
  ) +
  labs(
    x = "Overall ranking (the smaller the better)", 
    y = "Number of achievements (the higher the better)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10),
    axis.title = element_text(face = "bold", size = 12),
    axis.text = element_text(size = 10),
    panel.grid.minor = element_blank()
  ) +
  guides(size = "none") 
ggsave("Paleituo2-90.pdf",p2,width = 16,height = 16, units = "cm",dpi = 1000)

print(p2)


# Sensitivity Analysis

cat("\n======================================================\n")
cat("Sensitivity analysis results: First layer Pareto frontier (CV vs Time)\n")
cat("======================================================\n")

balanced_plan_1_analysis <- pareto_plans_1 %>%
  mutate(
    time_norm = time / max(time),
    cv_norm = cv / max(cv),
    euclidean_dist = sqrt(time_norm^2 + cv_norm^2),
    manhattan_dist = abs(time_norm) + abs(cv_norm)
  )

best_euclidean_1 <- balanced_plan_1_analysis %>% filter(euclidean_dist == min(euclidean_dist))
best_manhattan_1 <- balanced_plan_1_analysis %>% filter(manhattan_dist == min(manhattan_dist))

cat("The best solution selected by the Euclidean distance:\n")
print(best_euclidean_1[, c("sampling_plan", "time", "cv")])
cat("\nThe Manhattan distance selects the best solution:\n")
print(best_manhattan_1[, c("sampling_plan", "time", "cv")])


cat("\n======================================================\n")
cat("Sensitivity analysis results: Second layer Pareto frontier (Rank vs Target_count)\n")
cat("======================================================\n")

if (max(pareto_plans_2$target_count) == min(pareto_plans_2$target_count)) {
  target_diff <- 1
} else {
  target_diff <- max(pareto_plans_2$target_count) - min(pareto_plans_2$target_count)
}

if (max(pareto_plans_2$total_rank) == min(pareto_plans_2$total_rank)) {
  rank_diff <- 1
} else {
  rank_diff <- max(pareto_plans_2$total_rank) - min(pareto_plans_2$total_rank)
}

balanced_plan_2_analysis <- pareto_plans_2 %>%
  mutate(
    rank_norm = (total_rank - min(total_rank)) / rank_diff,
    target_norm = (max(target_count) - target_count) / target_diff,
    
    euclidean_dist = sqrt(rank_norm^2 + target_norm^2),
    
    manhattan_dist = abs(rank_norm) + abs(target_norm)
  )

best_euclidean_2 <- balanced_plan_2_analysis %>% filter(euclidean_dist == min(euclidean_dist))
best_manhattan_2 <- balanced_plan_2_analysis %>% filter(manhattan_dist == min(manhattan_dist))

cat("[Original Method] The final recommendation scheme selected by the Euclidean distance:\n")
print(best_euclidean_2[, c("sampling_plan", "total_rank", "target_count")])
cat("\n【Sensitivity Test】The final recommended solution selected based on Manhattan distance:\n")
print(best_manhattan_2[, c("sampling_plan", "total_rank", "target_count")])

if(identical(best_euclidean_2$sampling_plan, best_manhattan_2$sampling_plan)) {
  cat("\nConclusion: Perfect and stable! The Euclidean distance and the Manhattan distance have selected exactly the same optimal solution.\n")
} else {
  cat("\nConclusion: There are minor differences. Please check if the two schemes are close to each other on the Pareto frontier.\n")
}