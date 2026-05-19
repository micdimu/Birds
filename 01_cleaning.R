library(tidyverse)

# https://datadryad.org/dataset/doi:10.5061/dryad.1zcrjdg57
birds_morpho <- read.csv2("input/morpho_db.csv")

glimpse(birds_morpho)

sum(is.na(birds_morpho))

wNA <- which(is.na(birds_morpho), arr.ind = T)

# n of order, family, genera and species

birds_morpho |> 
        pull(Order) |> 
        unique() |> 
        length()

birds_morpho |> 
        pull(Family) |> 
        unique() |> 
        length()

birds_morpho |> 
        pull(species.name.birdlife) |> 
        word(1) |> 
        unique() |> 
        length() # n genera 320

birds_morpho |> 
        pull(species.name.birdlife) |> 
        unique() |> 
        length()

# Observation for each species

nobs_sp <- birds_morpho |>
        count(species.name.birdlife)

density(nobs_sp$n) |> 
        plot()

hist(nobs_sp$n)

# ratio male female 

birds_morpho |> 
        count(Sex) |> 
        mutate(perc = n/sum(n))

# dataset morpho contribution

birds_morpho |> 
        count(source_morph)

# filter only observation Tarsus and Wing lengths are present
# filter only obs that have sex information
# filter only species that have both male and female records

birds_f <- birds_morpho |> 
        filter(!is.na(Tarsus.Length), !is.na(Wing.Length)) |> 
        filter(!is.na(Sex)) |> 
        group_by(species.name.birdlife) |> 
        filter(n_distinct(Sex) > 1) |> 
        mutate(Sex = factor(Sex)) |> 
        ungroup()

saveRDS(birds_f, file = "input/celan_morpho.RDS")
