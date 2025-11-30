
install.packages("tidyverse")
install.packages("ggplot2")
install.packages("mlogit")
install.packages("survival")

library(tidyverse) # for better data handling
library(ggplot2) # for better vizualization
library(mlogit) # for conditional logit model
library(survival)

# load data
df <- read_csv(
    "fishing.csv"
)
df

# inspect data
str(df) # provides structure of dataset
sum(is.na(df)) # contains some NA
df <- df %>% drop_na # drop NA observations
sum(is.na(df)) # now all observations are non-NA

long_df <- df %>% pivot_longer(
    cols = c(price, crate, income),
    names_to = "variable",
    values_to = "value"
) # transform into 'long' format for vizualization

hist_plot <- ggplot(long_df, aes(x = value)) +
        geom_histogram(
            fill = "skyblue",
            color = "black"
        ) +
        facet_wrap(
            ~variable,
            scales = "free"
        ) +
        theme_minimal() +
        labs(
            title = "Fishing data",
            x = "Value",
            y = "Count"
        ) # create histogram
ggsave(
    "hist_1.pdf",
    width = 10,
    height = 6,
    units = "in",
    dpi = 300
) # save histogram

# function that returns summary statistics
col_stat <- function(x) {
    s_1 <- mean(x)
    s_2 <- sd(x)
    s_3 <- max(x)
    s_4 <- min(x)
    s_5 <- median(x)
    names_df <- c(
        "mean", "sd", "max", "min", "median"
    )
    res_df <- matrix(
        c(s_1, s_2, s_3, s_4, s_5),
        ncol = length(names_df),
        byrow = TRUE,
        dimnames = list(NULL, names_df)
    )
    return(res_df)
}

# summary statistics
for (i in seq_len(ncol(df))) {
  # only numeric columns
  if (is.numeric(df[[i]])) {
    cat(colnames(df)[i], "\n")
    print(col_stat(df[[i]]))
    print("-----------------------------------")
  }
}

df_clean <- df %>%
    filter(
        price < 1000,
        dpier >= 0,
        income > 0
    ) # clean data from 'weird' observations

df_summary <- df_clean %>%
  group_by(mode) %>%
  summarize(
    n = n(),
    across(
        c(
            pbeach, ppier, pprivate, pcharter,
            qbeach, qpier, qprivate, qcharter,
            income
        ),
        mean,
        na.rm = TRUE
    )
) # summarize according to choice

# create more useful graphs
df_summary_long <- df_summary %>%
  pivot_longer(
    cols = c(pbeach, ppier, pprivate, pcharter),
    names_to = "place",
    values_to = "value"
  )

ggplot(
    df_summary_long,
    aes(x = place, y = value, fill = place)
) + geom_col(
) + geom_text(
    aes(label = round(value, 0)),    # add values on bars
        vjust = -1,
        size = 3) +
  facet_wrap(~ mode) +
  labs(
    title = "Prices and choices",
    x = "Type",
    y = "Average price"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
)

ggsave(
    "prices.pdf",
    width = 10,
    height = 10,
    units = "in",
    dpi = 300
)

# prepare data for estimation
df_clean_df <- as.data.frame(df_clean)
df_clean_df$choice <- factor(
    df_clean_df$mode,
    levels = c(1, 2, 3, 4),
    labels = c("beach", "pier", "private", "charter")
)

colnames(df_clean_df) <- c(
    "mode", "price", "crate",
    "d.beach", "d.pier", "d.private", "d.charter",
    "p.beach", "p.pier", "p.private", "p.charter",
    "q.beach", "q.pier", "q.private", "q.charter",
    "income", "choice")
dm <- mlogit.data(
    df_clean_df,
    choice = "choice",
    shape = "wide",
    varying = c(8:15)
)
dm
# estimate conditional logit model
cl <- clogit(choice ~ p + q + strata(chid), data = dm)
summary(cl)

beta_p_hat <- as.double(cl$coefficients[1])
beta_c_hat <- as.double(cl$coefficients[2])

# function that returns predicted probabilities for each individual
p_hat <- function(i, j) {
    num <- exp(
        beta_p_hat * df_clean_df[i, 7 + j] + beta_c_hat * df_clean_df[i, 11 + j]
    )
    denom <- 0
    for (k in 1:4) {
        denom <- denom + exp(
        beta_p_hat * df_clean_df[i, 7 + k] + beta_c_hat * df_clean_df[i, 11 + k]
    )
    }
    res <- num / denom

    return(res)
}

# function that computes marginal effects
me <- function(change_in_prob, change_in_reg, reg) {
    sum <- 0
    if (reg == "price") {
        reg_coef <- beta_p_hat
        mult <- 100
    } else {
        reg_coef <- beta_c_hat
        mult <- 1
    }

    if (change_in_reg == change_in_prob) {
        delta <- 1
    } else {
        delta <- 0
    }

    for (i in seq_len(nrow(df_clean_df))) {
        sum <- sum + mult * p_hat(i, change_in_prob) * (
            delta - p_hat(i, change_in_reg)
        ) * reg_coef
    }

    res <- (1 / nrow(df_clean_df)) * sum

    return(res)
}

mat_p <- matrix(
    0,
    nrow = 4,
    ncol = 4
)
mat_c <- matrix(
    0,
    nrow = 4,
    ncol = 4
)

# summary tables
for (i in 1:4) {
    for (j in 1:4) {
        mat_p[i, j] <- me(i, j, "price")
        mat_c[i, j] <- me(i, j, "catch_rate")
    }
}
