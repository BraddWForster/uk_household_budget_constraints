##    Programme:  R
##
##    Objective: Create budget constraints for a UK family.
##
##    Plan of  :
##    Attack   :
##
##               1. Load in data.
##               2. Pick a family and collect prices and income.
##               3. 2-Goods.
##               4. 3-Goods.
##               5. Composite good.
##
##
##    Author   :  Bradd Forster
##
##    Data     :  Uses Data/Processed/family_product_v1.csv, made by build_family_data_v1.R from the
##                Living Costs and Food Survey, 2023-2024 (UK Data Service study 9468). The data are
##                not included in this repository.
##
##    Problems :  - run build_family_data_v1.R first
##                - pick a family with quantities (has_quantities is TRUE) that bought all three goods
##
################################################################################
## 0. Set up.
################################################################################

##  Clear the decks and load up some functionality
    ##
    rm(list=ls(all=TRUE))

##  Core libraries
    ##
    library(ggplot2)

##  Optional libraries
    ##
    library(plotly)  # for interactive HTML figures

##  Set up paths for working directories
    ##
    ##  Run this script with the working directory set to the project folder, which should contain
    ##  Data/Raw/ (the LCF files, see below) and Data/Processed/ (where the outputs are saved).
    ##
    processed_d <- "Data/Processed"

##  Setting the working directory
    ##
    setwd(processed_d)

##  Style for website graphs
    ##
    theme_mywebsite <- function(base_size = 9, base_family = "Montserrat") {
      theme_minimal(base_size = base_size, base_family = base_family) +
        theme(
          panel.background = element_rect(fill = "#132E35", color = "#132E35"),
          panel.grid.major = element_line(color = "#5A636A", linewidth = 0.2),
          panel.grid.minor = element_blank(),
          axis.title = element_text(size = base_size + 2, face = "bold", color = "#AFB3B7"),
          axis.text = element_text(size = base_size, color = "#AFB3B7"),
          legend.title = element_text(size = base_size + 1, face = "bold", color = "#AFB3B7"),
          legend.text = element_text(size = base_size, color = "#AFB3B7"),
          plot.title = element_text(size = base_size + 4, face = "bold", hjust = 0.5, color = "#AFB3B7"),
          plot.subtitle = element_text(size = base_size + 1, color = "#AFB3B7", hjust = 0.5),
          plot.background = element_rect(fill = "#132E35", color = "#132E35"),
          legend.position = "bottom",
          legend.background = element_blank(),
          legend.key = element_blank()
        )
    }  # make color = "orange" in the geom_...

##  Style for website 3D graphs
    ##
    layout_mywebsite_3d <- function(fig, xtitle = "x1", ytitle = "x2", ztitle = "x3", xrange = NULL, yrange = NULL, zrange = NULL) {
      fig %>%
        layout(
          scene = list(
            xaxis = list(title = xtitle, color = "#AFB3B7",
                         gridcolor = "#5A636A", zerolinecolor = "#5A636A",
                         backgroundcolor = "#132E35", range = xrange),
            yaxis = list(title = ytitle, color = "#AFB3B7",
                         gridcolor = "#5A636A", zerolinecolor = "#5A636A",
                         backgroundcolor = "#132E35", range = yrange),
            zaxis = list(title = ztitle, color = "#AFB3B7",
                         gridcolor = "#5A636A", zerolinecolor = "#5A636A",
                         backgroundcolor = "#132E35", range = zrange),
            bgcolor = "#132E35"
          ),
          paper_bgcolor = "#132E35",
          plot_bgcolor  = "#132E35",
          font = list(color = "#AFB3B7", family = "Montserrat"),
          legend = list(font = list(color = "#AFB3B7"))
        )
    }


################################################################################
## 1. Load in data.
################################################################################

family_product <- read.csv("family_product_v1.csv")  # one row per family and product, weekly and in pounds


################################################################################
##  2. Pick a family and collect prices and income.
################################################################################

# pick a family by its case number
family_id <- 5

family <- family_product[family_product$case == family_id,]

# see which products the family bought
family[c("product", "expenditure_week", "quantity_week", "quantity_unit", "unit_price")]

# collect the prices (eggs are priced each, everything else is per g or ml so * 1000 gives kg or litres)
p_eggs   <- family$unit_price[family$product == "Eggs"]                      # pounds per egg
p_muesli <- family$unit_price[family$product == "Muesli"] * 1000             # pounds per kg
p_milk   <- family$unit_price[family$product == "Semi-skimmed milk"] * 1000  # pounds per litre

# collect the income
m <- family$gross_income[1]  # gross weekly household income in pounds

# make sure every price was found
stopifnot(length(p_eggs) == 1, length(p_muesli) == 1, length(p_milk) == 1)
stopifnot(!is.na(c(p_eggs, p_muesli, p_milk, m)))

c(eggs = p_eggs, muesli = p_muesli, milk = p_milk, income = m)


################################################################################
##  3. 2-Goods.
################################################################################

p1 <- p_eggs    # price of good 1
p2 <- p_muesli  # price of good 2

x1 <- seq(from = 0, to = (m / p1), by = 0.1)  # setting up some amounts of good 1

x2 <- m / p2 - p1 / p2 * x1  # setting up some amounts of good 2

df <- data.frame(X1 = x1,
                 X2 = x2)

# budget set
fig_2goods_set <- ggplot() +
                    geom_area(data = df, aes(x = X1, y = X2), color = "orange") +
                    labs(x = "Eggs (per week)", y = "Muesli (kg per week)") +
                    theme_mywebsite()

fig_2goods_set

ggsave("fig_2goods_set_v1.png", plot = fig_2goods_set, width = 8, height = 5, dpi = 300)

# budget line
fig_2goods_line <- ggplot() +
                     geom_line(data = df, aes(x = X1, y = X2), color = "orange") +
                     labs(x = "Eggs (per week)", y = "Muesli (kg per week)") +
                     theme_mywebsite()

fig_2goods_line

ggsave("fig_2goods_line_v1.png", plot = fig_2goods_line, width = 8, height = 5, dpi = 300)

# slope of the budget line: kg of muesli given up for one more egg
-p1 / p2


################################################################################
##  4. 3-Goods.
################################################################################

p1 <- p_eggs    # price of good 1
p2 <- p_muesli  # price of good 2
p3 <- p_milk    # price of good 3

n <- 200  # length of the vectors

x1_vec <- seq(from = 0, to = m/p1, length.out = n)
x2_vec <- seq(from = 0, to = m/p2, length.out = n)

x3_mat <- outer(x1_vec, x2_vec, function(x1, x2) (m - p1 * x1 - p2 * x2) / p3)

x3_mat[x3_mat < 0] <- NA

# plotly reads the rows of z as y and the columns as x, so the matrix is transposed with t()
fig_3goods <- plot_ly(
                x = x1_vec,
                y = x2_vec,
                z = t(x3_mat),
                type = "surface",
                colorscale = list(c(0, 1), c("#5A636A", "#c4622d")),  # dark grey -> orange
                showscale = FALSE  # drop the colour legend/bar, keeps it clean
              ) %>%
                layout_mywebsite_3d(xtitle = "Eggs", ytitle = "Muesli (kg)", ztitle = "Semi-skimmed milk (litres)",
                                    xrange = c(0, m/p1),
                                    yrange = c(0, m/p2),
                                    zrange = c(0, m/p3))

fig_3goods

htmlwidgets::saveWidget(fig_3goods, "fig_3goods_v1.html", selfcontained = TRUE)


################################################################################
##  5. Composite good.
################################################################################

p1 <- p_eggs  # price of good 1
p2 <- 1       # price of the composite good, 1 pound buys 1 pound of everything else

x1 <- seq(from = 0, to = (m / p1), by = 0.1)  # setting up some amounts of good 1

x2 <- m / p2 - p1 / p2 * x1  # setting up some amounts of the composite good

df <- data.frame(X1 = x1,
                 X2 = x2)

fig_composite <- ggplot() +
                   geom_area(data = df, aes(x = X1, y = X2), color = "orange") +
                   labs(x = "Eggs (per week)", y = "Everything else (£ per week)") +
                   theme_mywebsite()

fig_composite

ggsave("fig_composite_v1.png", plot = fig_composite, width = 8, height = 5, dpi = 300)
