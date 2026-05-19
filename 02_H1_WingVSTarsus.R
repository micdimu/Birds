library(tidyverse)
library(patchwork)
library(gt)

### loadgtable### load data ###

clean_birds <- readRDS("input/celan_morpho.RDS")

### pivot longer Tarsus and Wing ###

l_birds <- clean_birds |> 
        select(Sex, 
               Species = species.name.birdlife,
               Wing.Length,
               Tarsus.Length) |> 
        mutate(Obs_ID = row_number()) |> 
        pivot_longer(cols = ends_with("Length")) |> 
        mutate(value = as.numeric(value))


den_plot <- l_birds |> 
        ggplot(mapping = aes(x = value)) +
        geom_density()+
        facet_wrap(~ name,  scales = "free")+
        theme_bw()
den_plot

#### wings vs tarsus

w_birds <- l_birds |> 
        pivot_wider(values_from = "value", names_from = "name")

p1 <- w_birds |> 
        ggplot(aes(x = Wing.Length, y = Tarsus.Length))+
        geom_point()+
        theme_bw()

p23 <- w_birds |> 
        ggplot(aes(x = Wing.Length, y = Tarsus.Length))+
        geom_point()+
        facet_wrap(~ Sex)+
        theme_bw()

p1/p23


### summary table of wings and tarsus across family ###

summary_family <- 
        clean_birds |> 
        select(Sex,
               Family,
               Wing.Length,
               Tarsus.Length) |> 
        mutate(Wing.Length = as.numeric(Wing.Length),
               Tarsus.Length = as.numeric(Tarsus.Length)) |> 
        group_by(Family, Sex) |> 
        summarise(across(ends_with("length"),
                         list(mean = mean, sd = sd),
                         .names = "{.col}.{.fn}")) |> 
        ungroup()


tab1 <- summary_family |>
        group_by(Family) |> 
        gt() |>
        tab_header(
                title = "Summary of wings and tarsus length for each family"
        ) |>
        fmt_number(
                columns = c(Wing.Length.mean, Wing.Length.sd,
                            Tarsus.Length.mean, Tarsus.Length.sd),
                decimals = 2
        ) |>
        cols_label(
                Family = "Family",
                Wing.Length.mean = "Mean wing length (mm)",
                Wing.Length.sd = "SD wing length",
                Tarsus.Length.mean = "Mean tarsus length (mm)",
                Tarsus.Length.sd = "SD tarsus length"
        ) 

tab1
