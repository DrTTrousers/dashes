ymin <- min(incidence$incidence_100000_pys_95CI_lower)
ymax <- max(incidence$incidence_100000_pys_95CI_lower)
xmin <- min(incidence$incidence_start_date)
xmax <- max(incidence$incidence_start_date)


p <- ggplot(data = incidence, aes(x = incidence_start_date, y = incidence_100000_pys, group = cdm_name)) +
  geom_point_interactive(aes(tooltip = paste0("Start Date: ", incidence_start_date, "\n", "Incidence: ", incidence_100000_pys), data_id = incidence_100000_pys)) +
  geom_line_interactive(aes(tooltip = paste0("Start Date: ", incidence_start_date, "\n", "Incidence: ", incidence_100000_pys), data_id = incidence_100000_pys)) +
  geom_ribbon_interactive(aes(ymin = ymin, ymax = ymax), alpha = 0.3, color = NA, show.legend = FALSE, fill = "grey70") +
  facet_wrap_interactive(~ denominator_sex + denominator_age_group, labeller = labeller_interactive())

pp <- girafe(ggobj = p)


