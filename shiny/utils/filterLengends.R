# Custom filtering function redundant legends from dynamic plots (see plotly bug: https://github.com/plotly/plotly.R/issues/378 )
filterLegends <- function(p,n_legends){
  # ggplotly bug, redundant legends, selecting all traces which have a lengend and removing the redundant ones:
  pp <- ggplotly(p,tooltip = c("x","y"))

  n_traces <- seq_along(pp$x$data)

  traces_with_fill <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ !is.null(pp$x$data[[i]]$fillcolor) }))]
  traces_with_markers <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$mode })) %in% "markers"]
  traces_with_legend <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$name != "" }))]

  traces_with_color <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$line$color != "transparent"}))]

  all_legends <- sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$name })
  legends <- unique(all_legends)

  traces_to_keep <- union(traces_with_legend,traces_with_color) #union(traces_with_legend,traces_with_fill) #traces_with_legend #setdiff(intersect(traces_with_legend,traces_with_color),traces_with_fill)

  match_legends <- match(legends,all_legends[traces_to_keep])
  match_legends <- match_legends[!is.na(match_legends)]

  traces_to_keep <- sort(traces_to_keep[match_legends])

  traces_to_keep <- traces_to_keep[1:n_legends]

  # Replace to TRUE the traces_to_keep:
  for (i in seq_along(pp$x$data)) {
    # message("current showlegend": pp$x$data[[i]]$showlegend)
    pp$x$data[[i]]$showlegend <- i %in% traces_to_keep
  }


  return(pp)
}
