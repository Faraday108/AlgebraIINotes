spacer <- function(space = 2) {
    sprintf('::: {pdf}\n\\vspace{%dcm}\n:::\n\n:::: {html}\n::: {style="height: %dpx;"}\n:::\n::::', space, space*25)
}

library(ggplot2)
library(ggrepel)
library(tidyverse)
library(ggarrow)
gg_norm_region <- function(lower = -1, upper = 1, mean = mean, sd = sd) {
    lb <- mean - 3*sd
    ub <- mean + 3*sd
    ggplot2::ggplot() + 
        theme_minimal(base_size = 14) + 
        theme(panel.grid.major = element_blank(), 
              panel.grid.minor = element_blank(),
              axis.line = element_line(colour = "black")) + 
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "#00674E", xlim = c(lower,upper), 
                  args = list(mean = mean, sd = sd)) +
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "lightgrey", xlim = c(lb,lower),
                  args = list(mean = mean, sd = sd)) +
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "lightgrey", xlim = c(ub,upper),
                  args = list(mean = mean, sd = sd)) + 
        stat_function(fun = dnorm, geom = "function",
                      args = list(mean = mean, sd = sd)) + 
        geom_vline(xintercept = mean, color = "black", linetype = "dashed") + 
        scale_x_continuous(breaks = c(lower,mean,upper), 
                           limits = c(lb,ub)) + 
        scale_y_continuous(labels = NULL) + 
        labs(y = "", x = "")}

# Plotting function that shows a normal distribution with labeled alpha/2 regions
# and Confidence Level as CL=1-alpha
gg_norm_CI <- function(lower = -2, upper = 2, mean = mean, sd = sd) {
    lb <- mean - 3*sd
    ub <- mean + 3*sd
    ggplot2::ggplot() + 
        theme_minimal(base_size = 14) + 
        theme(panel.grid.major = element_blank(), 
              panel.grid.minor = element_blank(),
              axis.line = element_line(colour = "black"), 
              axis.ticks.x = element_line(linewidth = 1)) + 
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "#00674E", xlim = c(lower,upper), 
                  args = list(mean = mean, sd = sd)) +
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "lightgrey", xlim = c(lb,lower),
                  args = list(mean = mean, sd = sd)) +
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "lightgrey", xlim = c(ub,upper),
                  args = list(mean = mean, sd = sd)) + 
        stat_function(fun = dnorm, geom = "function",
                      args = list(mean = mean, sd = sd)) + 
        scale_x_continuous(breaks = c(lower,mean,upper), 
                           limits = c(lb,ub), 
                           labels = c(expression(bar(x)-EBM), 
                                      expression(bar(x)), 
                                      expression(bar(x)+EBM))) + 
        scale_y_continuous(labels = NULL) + 
        annotate("text", 
                 x = c(-2.5,2.5,2), 
                 y = c(.1,.1,.25), 
                 label = c("alpha/2", "alpha/2","CL*'='*1-alpha"), parse = TRUE) + 
        geom_segment(aes(x = c(-2.5, 2.5,1.5), 
                         y = c(.08, .08,.25), 
                         xend = c(-2.25, 2.25,.75), 
                         yend = c(.020, 0.020,.25)), 
                     arrow = arrow(length = unit(.25, "cm"))) + 
        labs(y = "", x = "")}

# Plotting function for a normal distribution that shows a highlighted region
# for the confidence interval, and area above and below. 
gg_norm_CI_CL <- function(CL = .9, mean = 0, sd = 1, mean_label = FALSE) {
    lb <- mean - 3*sd # plot lower bound
    ub <- mean + 3*sd # plot upper bound
    alpha <- (1-CL)
    CL_b <- qnorm(1-alpha/2) # Confidence Interval bound
    x_label1 <- (2*mean + sd*(CL_b+3))/2 # interval label x-value
    x_label2 <- (2*mean - sd*(CL_b+3))/2 # interval label x-value
    y_max <- 1/(sd*sqrt(2*pi))
    ggplot2::ggplot() + 
        theme_minimal(base_size = 14) + 
        theme(panel.grid.major = element_blank(), 
              panel.grid.minor = element_blank(),
              axis.line = element_line(colour = "black")) + 
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "#00674E", xlim = c(mean-CL_b*sd,mean + CL_b*sd), 
                  args = list(mean = mean, sd = sd)) +
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "lightgrey", xlim = c(lb,mean-CL_b*sd),
                  args = list(mean = mean, sd = sd)) +
        geom_area(aes(c(lb,ub)), 
                  stat = "function", fun = dnorm, 
                  fill = "lightgrey", xlim = c(ub,mean+CL_b*sd),
                  args = list(mean = mean, sd = sd)) + 
        stat_function(fun = dnorm, geom = "function",
                      args = list(mean = mean, sd = sd)) +
        scale_y_continuous(labels = NULL) + 
        geom_segment(aes(x = c(mean-2.5*sd,mean+2.5*sd,mean+2*sd), 
                         y = c(y_max*.3, y_max*.3, y_max*.8), 
                         xend = c(x_label2, x_label1,mean+.75*sd), 
                         yend = c(y_max*.1, y_max*.1, y_max*.7)), 
                     arrow = arrow(length = unit(.25, "cm"))) + 
        annotate("label", 
                 label.size = 0,
                 x = c(mean-2.5*sd,mean+2.5*sd,mean+2*sd), 
                 y = c(y_max*.3,y_max*.3,y_max*.8), 
                 label = c(alpha/2, alpha/2,paste("CL =",CL)), 
                 fill = "white") + 
        labs(y = "", x = "") + 
        scale_x_continuous(breaks = if (mean_label) c(mean) else NULL) + 
        if (mean_label) geom_vline(aes(xintercept = mean), 
                                   color = "black", linetype = "dashed") else NULL
}

library(ggplot2)

gg_t <- function(df = c(5)) {
    lb <- -4.5
    ub <- 4.5
    
    ggplot() +
        theme_minimal(base_size = 14) +
        theme(panel.grid.major = element_blank(),
              panel.grid.minor = element_blank(),
              axis.line = element_line(colour = "black")) +
        scale_x_continuous(breaks = 2 * (-2:2), limits = c(lb, ub)) +
        scale_y_continuous(labels = NULL) +
        labs(y = "", x = "") +
        purrr::map(df, ~ stat_function(fun = dt, geom = "function",
                                       args = list(df = .x),
                                       aes(color = factor(.x)))) +
        scale_color_discrete(name = "df", 
                             labels = lapply(df, function(d) bquote(nu == .(d))))
}

# Example usage
gg_t(c(2, 5, 10, 30))

## Algebra II Functions
# --- Setup a custom theme for notes ---
theme_notes <- function(show_axis_titles = FALSE) {
    t <- theme_minimal(base_size = 14, base_family = "serif") +
        theme(
            plot.title = element_text(hjust = 0.5, face = "bold"),
            axis.text = element_text(size = 12),
            panel.grid.major = element_line(color = "grey80", linewidth = 0.3),
            panel.grid.minor = element_blank(),
            axis.line = element_line(color = "black", linewidth = 0.5),
            panel.border = element_blank()
        )
    
    if (!show_axis_titles) {
        t <- t + theme(axis.title = element_blank())
    }
    
    return(t)
}

# --- Function plotting helper ---
plot_function <- function(fun,
                          xlim = c(-10, 10),
                          ylim = NULL,
                          n = 400,
                          title = NULL,
                          asp = NULL,
                          show_axis_titles = FALSE,
                          x_breaks = NULL,
                          y_breaks = NULL) {
    
    p <- ggplot() +
        geom_function(fun = fun, color = "blue", linewidth = 1, xlim = xlim) +
        geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
        geom_vline(xintercept = 0, color = "black", linewidth = 0.4) +
        labs(title = title) +
        theme_notes(show_axis_titles = show_axis_titles)
    
    # Apply ylim if provided 
    if(!is.null(ylim)) {
        p <- p + coord_cartesian(ylim=ylim)
    }
    
    # Apply custom breaks if provided
    if (!is.null(x_breaks)) {
        p <- p + scale_x_continuous(breaks = x_breaks)
    }
    if (!is.null(y_breaks)) {
        p <- p + scale_y_continuous(breaks = y_breaks)
    }
    
    # Preserve aspect ratio if specified
    if (!is.null(asp)) {
        p <- p + coord_fixed(ratio = asp)
    }
    
    return(p)
}

plot_function_arrows <- function(fun,xlim=c(-10,10), 
                                 asp=NULL){
    data <- seq(xlim[1],xlim[2], length.out=500) %>% 
        data.frame(x=.,y=fun(.))
    
    p <- data %>%
        ggplot(aes(x=x,y=y)) + 
        geom_arrow(color="blue",linewidth=.8,
                   arrow_head = arrow_head_wings(offset = 20, inset = 30), # arrow at end
                   arrow_fins = arrow_head_wings(offset = 20, inset = 30)) + # arrow at beginning 
        
        theme_void() + 
        # x-axis
        geom_arrow(data=data.frame(x=c(xlim[1]-.1*diff(xlim),xlim[2]+.1*diff(xlim)),
                                   y=c(0,0)), 
                   linewidth=.4,
                   length=8,
                   arrow_head=arrow_head_wings(), 
                   arrow_fins=arrow_head_wings()) + 
        # y-axis
        geom_arrow(data=data.frame(x=c(0,0),y=c(min(data$y)-.1*diff(range(data$y)),
                                                max(data$y)+.1*diff(range(data$y)))),
                   linewidth=.4,
                   length=8,
                   arrow_head=arrow_head_wings(),
                   arrow_fins=arrow_head_wings()) +
        annotate(geom="text", x=max(data$x),
                 y=-.05*diff(range(data$y)),label="italic(x)",parse=TRUE) + 
        annotate(geom="text", x=.05*diff(range(data$x)),
                 y=max(data$y),label="italic(y)",parse=TRUE)
    if(!is.null(asp)) {
        p <- p + coord_fixed(ratio=asp)
    }
    p
}

plot_function2 <- function(fun,
                          xlim = c(-10, 10),
                          n = 400,
                          title = NULL,
                          asp = 1,
                          show_axis_titles = FALSE,
                          x_breaks = NULL,
                          y_breaks = NULL,
                          x_minor_breaks = NULL,
                          y_minor_breaks = NULL) {
    
    p <- ggplot() +
        geom_function(fun = fun, color = "blue", linewidth = 1, xlim = xlim) +
        geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
        geom_vline(xintercept = 0, color = "black", linewidth = 0.4) +
        labs(title = title) +
        theme_notes(show_axis_titles = show_axis_titles)
    
    # Apply custom axis breaks and minor gridlines if provided
    if (!is.null(x_breaks) || !is.null(x_minor_breaks)) {
        p <- p + scale_x_continuous(
            breaks = x_breaks,
            minor_breaks = x_minor_breaks
        )
    }
    if (!is.null(y_breaks) || !is.null(y_minor_breaks)) {
        p <- p + scale_y_continuous(
            breaks = y_breaks,
            minor_breaks = y_minor_breaks
        )
    }
    
    # Preserve aspect ratio if specified
    if (!is.null(asp)) {
        p <- p + coord_fixed(ratio = asp)
    }
    
    return(p)
}


plot_mult_function <- function(fun, xlim = c(-10, 10), ylim = NULL, title = NULL, colors = NULL) {
    # Ensure fun is always a list
    if (!is.list(fun)) fun <- list(fun)
    
    # Default colors if not provided
    if (is.null(colors)) {
        colors <- scales::hue_pal()(length(fun))
    }
    
    p <- ggplot()
    
    # Add each function
    for (i in seq_along(fun)) {
        p <- p + geom_function(fun = fun[[i]], color = colors[i], linewidth = 1,xlim=xlim)
    }
    
    # Add axes
    p <- p +
        geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
        geom_vline(xintercept = 0, color = "black", linewidth = 0.4) +
        coord_fixed() +
        labs(title = title) +
        theme_notes()
    
    return(p)
}

# --- Blank coordinate axes with same styling ---
blank_axes <- function(xlim = c(-10, 10), ylim = c(-10, 10), title = NULL, asp = NULL, x_breaks = NULL, y_breaks = NULL) {
    p <- ggplot(data=data.frame(x=xlim,y=ylim),aes(x=x,y=y)) +
        geom_blank() +
        geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
        geom_vline(xintercept = 0, color = "black", linewidth = 0.4) +
        labs(title = title) +
        theme_notes()
    
    # Apply custom breaks if provided
    if (!is.null(x_breaks)) {
        p <- p + scale_x_continuous(breaks = x_breaks)
    }
    if (!is.null(y_breaks)) {
        p <- p + scale_y_continuous(breaks = y_breaks)
    }
    
    # Preserve aspect ratio if specified
    if (!is.null(asp)) {
        if(is.character(asp) && asp == "square") {
            p <- p + coord_fixed(ratio = diff(xlim)/diff(ylim))
        } else if(is.numeric(asp)) {
        p <- p + coord_fixed(ratio = asp)
        }
    }
    return(p)
}

library(ggplot2)

number_line <- function(start, stop, by = 1, tick_labels = TRUE) {
    ticks <- seq(start+1, stop-1, by = by)
    
    # Single-row data frame for the main number line
    df_line <- data.frame(x = start, xend = stop, y = 0, yend = 0)
    
    # Tick mark positions
    df_ticks <- data.frame(x = ticks, ystart = -0.01, yend = 0.01)
    
    p <- ggplot() +
        geom_segment(data = df_line, aes(x = x, xend = xend, y = y, yend = yend),
                     color = "black", arrow = arrow(length = unit(0.5, "cm"), ends = "both", type = "closed")) +
        geom_segment(data = df_ticks, aes(x = x, xend = x, y = ystart, yend = yend),
                     color = "black") +
        theme_void() +
        coord_cartesian(xlim = c(start - 0.5, stop + 0.5), ylim = c(-0.1, 0.1))
    
    # Optional tick labels
    if (tick_labels) {
        p <- p +
            geom_text(data = data.frame(x = ticks, y = -0.02, label = ticks),
                      aes(x = x, y = y, label = label), size = 3)
    }
    
    return(p)
}

