library(dplyr)
library(ggplot2)
library(ggiraph)
library(ggbeeswarm)

cv1_pred_plot <- function(aux_out, p, top = TRUE){
  keep_envs <- sort(unique(aux_out %>% filter(Set %in% 'TRN') %>% .$EID))
  quantiles <- aux_out %>%
    filter(EID %in% keep_envs) %>%
    group_by(EID) %>%
    summarize(topq = quantile(yHat, 1-p), botq = quantile(yHat, p)) %>%
    mutate(x = as.numeric(factor(EID)),
           xstart = x - .6, xend = x + .6)
  quantiles$yint <- quantiles$botq
  if (top){quantiles$yint <- quantiles$topq}

  df <- aux_out %>%
    filter(EID %in% keep_envs) %>%
    right_join(quantiles[,c('EID', 'topq', 'botq')]) %>%
    mutate(
      EID = factor(EID, levels = keep_envs),
      plot_group = case_when(
      Set == "TRN" ~ "TRN",
      new_gen       ~ "PRD (CV1)",
      TRUE          ~ "PRD (CV2)"
    ))
  df$hl <- if (top) df$yHat > df$top else df$yHat < df$bot
  df$color_group <- ifelse(df$hl, df$plot_group, "other")

  trn_obs <- aux_out %>%
    filter(Set == "TRN") %>%
    group_by(GID) %>%
    summarize(first_env = sort(unique(as.character(EID)))[1],
              n_envs = n_distinct(EID), .groups = "drop")

  df <- df %>%
    left_join(trn_obs, by = "GID") %>%
    mutate(obs_label = case_when(
      new_gen     ~ "Never observed in training",
      n_envs == 1 ~ paste0("Observed in: ", first_env),
      TRUE        ~ paste0("Observed in: ", first_env, " and ", n_envs - 1, " other(s)")
    ))

  p <- ggplot(df, aes(x = EID, y = yHat, color = color_group, alpha = hl,
                      tooltip = paste0("GID: ", GID, " | EID: ", EID, "\nyHat: ", round(yHat, 3), "\n", obs_label),
                      data_id = GID)) +
    geom_point_interactive(data = subset(df, color_group == "other"), size = 1, position = position_quasirandom()) +
    geom_point_interactive(data = subset(df, color_group != "other"), size = 1, position = position_quasirandom()) +
    geom_segment(data = quantiles,
                 aes(x = xstart, xend = xend, y = yint, yend = yint),
                 inherit.aes = FALSE,
                 color = "darkgray", size = 0.5, linetype = 'dashed')+
    scale_alpha_manual(values = c(0.15, 1))+
    scale_color_manual(name = "Prediction class",
                       values = c("TRN" = "#0021A5", "PRD (CV2)" = "#FA4616", "PRD (CV1)" = "#27AE60", "other" = "gray80"),
                       breaks = c("TRN", "PRD (CV2)", "PRD (CV1)"))+
    guides(alpha = 'none')+
    labs(y = 'Predicted value')+
    coord_flip()+
    theme_light()+
    theme(axis.text = element_text(size = 10),
          axis.title = element_text(size = 12, face = 'bold'),
          legend.text = element_text(size = 10),
          legend.title = element_text(size = 12, face = 'bold'))

  girafe(ggobj = p)
}

cv0_radial_plot <- function(aux_out, k, target_env, top = TRUE, cv0_only = FALSE) {

  trn_envs <- sort(unique(aux_out$EID[aux_out$Set == "TRN"]))
  n_envs   <- length(trn_envs)

  prd_cands <- aux_out %>% filter(EID == target_env, Set == "PRD")
  if (cv0_only) prd_cands <- prd_cands %>% filter(new_gen == FALSE)

  trn_obs <- aux_out %>%
    filter(Set == "TRN") %>%
    group_by(GID) %>%
    summarize(first_env = sort(unique(as.character(EID)))[1],
              n_envs    = n_distinct(EID), .groups = "drop") %>%
    mutate(obs_label = case_when(
      n_envs == 1 ~ paste0("Observed in: ", first_env),
      TRUE        ~ paste0("Observed in: ", first_env, " and ", n_envs - 1, " other(s)")
    ))

  prd_ranked <- prd_cands %>%
    mutate(target_rank = rank(-yHat, ties.method = "random")) %>%
    arrange(target_rank) %>%
    left_join(trn_obs %>% dplyr::select(GID, obs_label), by = "GID") %>%
    mutate(obs_label = if_else(new_gen | is.na(obs_label), "Never observed in training", obs_label))

  n_genos   <- nrow(prd_ranked)
  top_k_gids <- if (top) {
    prd_ranked %>% slice_head(n = k) %>% pull(GID)
  } else {
    prd_ranked %>% slice_tail(n = k) %>% pull(GID)
  }

  r_in       <- 0.4
  r_out      <- 0.8
  label_r    <- 0.93
  sector_gap <- 0.15
  sector_span <- (2 * pi / n_envs) * (1 - sector_gap)

  inner_list <- list()
  outer_list <- list()
  lines_list <- list()

  for (ei in seq_along(trn_envs)) {
    env           <- trn_envs[ei]
    sector_center <- (ei - 1) / n_envs * 2 * pi - pi / 2

    inner_angles <- sector_center - sector_span / 2 +
      (prd_ranked$target_rank / (n_genos + 1)) * sector_span

    inner_df <- prd_ranked %>%
      mutate(
        angle      = inner_angles,
        x          = r_in * cos(angle),
        y          = r_in * sin(angle),
        ring       = "inner",
        sector_env = env,
        is_topk    = GID %in% top_k_gids,
        color_group = case_when(!is_topk ~ "other", new_gen ~ "PRD (CV00)", TRUE ~ "PRD (CV0)"),
        tooltip    = paste0("GID: ", GID, " | EID: ", target_env, "\nyHat: ", round(yHat, 3), "\n", obs_label)
      )

    trn_data <- aux_out %>%
      filter(EID == env, Set == "TRN", GID %in% prd_ranked$GID) %>%
      mutate(trn_rank = rank(-yHat, ties.method = "random")) %>%
      arrange(trn_rank)

    if (nrow(trn_data) == 0) next
    n_trn <- nrow(trn_data)

    outer_angles <- sector_center - sector_span / 2 +
      (trn_data$trn_rank / (n_trn + 1)) * sector_span

    outer_df <- trn_data %>%
      left_join(prd_ranked %>% dplyr::select(GID, obs_label), by = "GID") %>%
      mutate(
        angle      = outer_angles,
        x          = r_out * cos(angle),
        y          = r_out * sin(angle),
        ring       = "outer",
        sector_env = env,
        is_topk    = GID %in% top_k_gids,
        color_group = if_else(is_topk, "TRN", "other"),
        tooltip    = paste0("GID: ", GID, " | EID: ", env, "\nyHat: ", round(yHat, 3), "\n", obs_label)
      )

    line_df <- inner_df %>%
      dplyr::select(GID, x, y, is_topk) %>%
      dplyr::rename(x_in = x, y_in = y) %>%
      inner_join(outer_df %>% dplyr::select(GID, x, y) %>% dplyr::rename(x_out = x, y_out = y),
                 by = "GID")

    inner_list[[ei]] <- inner_df
    outer_list[[ei]] <- outer_df
    lines_list[[ei]] <- line_df
  }

  all_inner <- bind_rows(inner_list)
  all_outer <- bind_rows(outer_list)
  all_lines <- bind_rows(lines_list)

  sector_labels <- data.frame(
    env   = trn_envs,
    angle = (seq_along(trn_envs) - 1) / n_envs * 2 * pi - pi / 2
  ) %>% mutate(
    x     = label_r * cos(angle),
    y     = label_r * sin(angle),
    hjust = case_when(cos(angle) >  0.1 ~ 0, cos(angle) < -0.1 ~ 1, TRUE ~ 0.5),
    vjust = case_when(sin(angle) >  0.1 ~ 0, sin(angle) < -0.1 ~ 1, TRUE ~ 0.5)
  )

  color_vals <- c("TRN" = "#0021A5", "PRD (CV0)" = "#FA4616",
                  "PRD (CV00)" = "#27AE60", "other" = "gray80")

  p <- ggplot() +
    annotate("path",
             x = r_in  * cos(seq(0, 2 * pi, length.out = 300)),
             y = r_in  * sin(seq(0, 2 * pi, length.out = 300)),
             color = "gray90", linewidth = 0.3) +
    annotate("path",
             x = r_out * cos(seq(0, 2 * pi, length.out = 300)),
             y = r_out * sin(seq(0, 2 * pi, length.out = 300)),
             color = "gray90", linewidth = 0.3) +
    geom_segment(data = filter(all_lines, !is_topk),
                 aes(x = x_in, xend = x_out, y = y_in, yend = y_out),
                 color = "gray60", alpha = 0.25, linewidth = 0.25) +
    geom_segment(data = filter(all_lines,  is_topk),
                 aes(x = x_in, xend = x_out, y = y_in, yend = y_out),
                 color = "black", linewidth = 0.8) +
    geom_point_interactive(data = filter(all_inner, !is_topk),
                           aes(x = x, y = y, tooltip = tooltip, data_id = GID),
                           color = "gray80", size = 0.8, alpha = 0.5) +
    geom_point_interactive(data = filter(all_outer, !is_topk),
                           aes(x = x, y = y, tooltip = tooltip, data_id = GID),
                           color = "gray80", size = 0.8, alpha = 0.5) +
    geom_point_interactive(data = filter(all_inner, is_topk),
                           aes(x = x, y = y, color = color_group,
                               tooltip = tooltip, data_id = GID), size = 2.5) +
    geom_point_interactive(data = filter(all_outer, is_topk),
                           aes(x = x, y = y, color = color_group,
                               tooltip = tooltip, data_id = GID), size = 2.5) +
    geom_text(data = sector_labels,
              aes(x = x, y = y, label = env, hjust = hjust, vjust = vjust),
              size = 3.5, fontface = "bold") +
    scale_color_manual(name = "Prediction class", values = color_vals,
                       breaks = c("TRN", "PRD (CV0)", "PRD (CV00)")) +
    coord_equal(xlim = c(-1.1, 1.1), ylim = c(-1.1, 1.1)) +
    theme_void() +
    theme(legend.position = "bottom",
          legend.text  = element_text(size = 11),
          legend.title = element_text(size = 12, face = "bold"))

  girafe(ggobj = p)
}
