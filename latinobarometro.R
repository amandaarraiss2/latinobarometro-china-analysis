rm(list=ls())

library(haven)
library(readr)
library(dplyr)
library(ggplot2)
library(sf)
library(rnaturalearth)

base_path <- "data/"

country_lookup <- data.frame(
  IDENPA = c(32, 68, 76, 152, 170, 188, 192, 214, 218, 222, 320, 340, 484, 558, 591, 600, 604, 858, 862),
  pais_nome = c("Argentina", "Bolivia", "Brasil", "Chile", "Colombia", "Costa Rica", 
                "Cuba", "Republica Dominicana", "Ecuador", "El Salvador", "Guatemala", 
                "Honduras", "Mexico", "Nicaragua", "Panama", "Paraguay", "Peru", 
                "Uruguay", "Venezuela"),
  iso_code = c("ARG", "BOL", "BRA", "CHL", "COL", "CRI", "CUB", "DOM", "ECU", "SLV", 
               "GTM", "HND", "MEX", "NIC", "PAN", "PRY", "PER", "URY", "VEN")
)

world <- ne_countries(scale = "medium", returnclass = "sf")
latam_map <- world %>% filter(iso_a3 %in% country_lookup$iso_code)

# ---- 2002 ---- #

df_2002 <- read_dta(
  paste0(base_path, "2002_dta/Latinobarometro_2002_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)
names(df_2002) <- tolower(names(df_2002))

china_2002 <- df_2002 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(p56stc))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR CHART (clean axis + global legend)

china_2002 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n / sum(n)) %>%
  ggplot(aes(x = factor(opinion), y = pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d", "2"="#fb6a4a", "3"="#fcae91", "4"="#fee5d9"),
    name = "Opinion",
    labels = c(
      "1 = Very favorable",
      "2 = Favorable",
      "3 = Unfavorable",
      "4 = Very unfavorable"
    )
  ) +
  labs(
    title = "Opinion on China - 2002",
    x = "Response",
    y = "Share"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom"
  )

# MAP
map_2002 <- china_2002 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2002, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2002", fill="Average") +
  theme_void()

# ---- 2003 ---- #

df_2003 <- read_dta(
  paste0(base_path, "2003_dta/Latinobarometro_2003_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)

names(df_2003) <- tolower(names(df_2003))

china_2003 <- df_2003 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(p44std))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2003 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2003", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2003 <- china_2003 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2003, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2003", fill="Average") +
  theme_void()

# ---- 2004 ---- #

df_2004 <- read_dta(
  paste0(base_path, "2004_dta/Latinobarometro_2004_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)

names(df_2004) <- tolower(names(df_2004))

china_2004 <- df_2004 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(p70std))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2004 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2004", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2004 <- china_2004 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2004, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2004", fill="Average") +
  theme_void()

# ---- 2005 ---- #

df_2005 <- read_dta(
  paste0(base_path, "2005_dta/Latinobarometro_2005_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)

names(df_2005) <- tolower(names(df_2005))

china_2005 <- df_2005 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(p56std))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2005 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2005", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2005 <- china_2005 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2005, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2005", fill="Average") +
  theme_void()

# ---- 2006 ---- #

df_2006 <- read_dta(
  paste0(base_path, "2006_dta/Latinobarometro_2006_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)
names(df_2006)

names(df_2006) <- tolower(names(df_2006))

china_2006 <- df_2006 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p53st_d`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2006 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2006", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2006 <- china_2006 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2006, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2006", fill="Average") +
  theme_void()

# ---- 2007 ---- #

df_2007 <- read_dta(
  paste0(base_path, "2007_dta/Latinobarometro_2007_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)

names(df_2007) <- tolower(names(df_2007))

china_2007 <- df_2007 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p35st_d`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2007 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2007", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2007 <- china_2007 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2007, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2007", fill="Average") +
  theme_void()

# ---- 2008 ---- #

df_2008 <- read_dta(
  paste0(base_path, "2008_dta/Latinobarometro_2008_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)

names(df_2008) <- tolower(names(df_2008))

china_2008 <- df_2008 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p35st_d`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2008 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2008", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2008 <- china_2008 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2008, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2008", fill="Average") +
  theme_void()

# ---- 2009 ---- #

df_2009 <- read_dta(
  paste0(base_path, "2009_dta/Latinobarometro_2009_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)

names(df_2009) <- tolower(names(df_2009))

china_2009 <- df_2009 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p42st_d`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2009 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2009", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2009 <- china_2009 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2009, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2009", fill="Average") +
  theme_void()

# ---- 2010 ---- #

df_2010 <- read_dta(
  paste0(base_path, "2010_dta/Latinobarometro_2010_datos_esp_v2014_06_27.dta"),
  encoding = "latin1"
)

names(df_2010) <- tolower(names(df_2010))

china_2010 <- df_2010 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p39st_d`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2010 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2010", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2010 <- china_2010 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2010, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2010", fill="Average") +
  theme_void()

# ---- 2011 ---- #

df_2011 <- read_dta(
  paste0(base_path, "2011_dta/Latinobarometro_2011_esp.dta"),
  encoding = "latin1"
)

names(df_2011) <- tolower(names(df_2011))

china_2011 <- df_2011 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p44st_c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2011 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2011", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2011 <- china_2011 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2011, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2011", fill="Average") +
  theme_void()

# ---- 2013 ---- #

df_2013 <- read_dta(
  paste0(base_path, "2013_dta/Latinobarometro2013.dta"),
  encoding = "latin1"
)

names(df_2013) <- tolower(names(df_2013))

china_2013 <- df_2013 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p48st_c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2013 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2013", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2013 <- china_2013 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2013, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2013", fill="Average") +
  theme_void()

# ---- 2015 ---- #

df_2015 <- read_dta(
  paste0(base_path, "2015_dta/Latinobarometro_2015_Esp.dta"),
  encoding = "latin1"
)

names(df_2015) <- tolower(names(df_2015))

china_2015 <- df_2015 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p35st_c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2015 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2015", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2015 <- china_2015 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2015, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2015", fill="Average") +
  theme_void()

# ---- 2016 ---- #

df_2016 <- read_dta(
  paste0(base_path, "2016_dta/Latinobarometro2016Esp_v20170205.dta"),
  encoding = "latin1"
)

names(df_2016)
names(df_2016) <- tolower(names(df_2016))

china_2016 <- df_2016 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p46stc`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2016 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2016", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2016 <- china_2016 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2016, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2016", fill="Average") +
  theme_void()

# ---- 2017 ---- #

df_2017 <- read_dta(
  paste0(base_path, "2017_dta/Latinobarometro2017Esp_v20180117.dta"),
  encoding = "latin1"
)
names(df_2017) 

names(df_2017) <- tolower(names(df_2017))

china_2017 <- df_2017 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p45st_c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2017 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2017", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2017 <- china_2017 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2017, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2017", fill="Average") +
  theme_void()

# ---- 2018 ---- #

df_2018 <- readRDS(
  paste0(base_path, "2018_R/2018_R.rds")
)
names(df_2018)
names(df_2018) <- tolower(names(df_2018))

china_2018 <- df_2018 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p40st.c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2018 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2018", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2018 <- china_2018 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2018, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2018", fill="Average") +
  theme_void()

# ---- 2020 ---- #

df_2020 <- readRDS(
  paste0(base_path, "2020_RDS/2020_RDS.rds")
)
names(df_2020)

names(df_2020) <- tolower(names(df_2020))

china_2020 <- df_2020 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p30st_c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2020 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2020", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2020 <- china_2020 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2020, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2020", fill="Average") +
  theme_void()

# ---- 2023 ---- #

df_2023 <- readRDS(
  paste0(base_path, "2023_RDS/Latinobarometro_2023_Esp_Rds_v1_0.rds")
)
names(df_2023)
names(df_2023) <- tolower(names(df_2023))

china_2023 <- df_2023 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p23st_c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2023 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2023", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2023 <- china_2023 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2023, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2023", fill="Average") +
  theme_void()

# ---- 2024 ---- #

df_2024 <- read.csv(
  paste0(base_path, "2024_csv/Latinobarometro_2024_Csv_esp_v20250817.csv"),
  fileEncoding = "latin1",
  sep = ";"
)

names(df_2024)
names(df_2024) <- tolower(names(df_2024))

china_2024 <- df_2024 %>%
  mutate(
    id = as.numeric(as.character(idenpa)),
    opinion = as.numeric(as.character(`p29st.c`))
  ) %>%
  filter(opinion %in% 1:4) %>%
  left_join(country_lookup, by = c("id" = "IDENPA")) %>%
  filter(!is.na(iso_code))

# BAR
china_2024 %>%
  count(pais_nome, opinion) %>%
  group_by(pais_nome) %>%
  mutate(pct = n/sum(n)) %>%
  ggplot(aes(factor(opinion), pct, fill = factor(opinion))) +
  geom_col() +
  facet_wrap(~pais_nome) +
  scale_fill_manual(
    values = c("1"="#cb181d","2"="#fb6a4a","3"="#fcae91","4"="#fee5d9"),
    name = "Opinion",
    labels = c("1 = Very favorable","2 = Favorable","3 = Unfavorable","4 = Very unfavorable")
  ) +
  labs(title="Opinion on China - 2024", x="Response", y="Share") +
  theme_minimal() +
  theme(legend.position="bottom")

# MAP
map_2024 <- china_2024 %>%
  group_by(iso_code) %>%
  summarise(mean_op = mean(opinion, na.rm=TRUE), .groups="drop")

latam_map %>%
  left_join(map_2024, by=c("iso_a3"="iso_code")) %>%
  ggplot() +
  geom_sf(aes(fill=mean_op), color="white", size=0.1) +
  scale_fill_distiller(palette="Reds", direction=-1, na.value="grey90") +
  labs(title="Opinion on China - 2024", fill="Average") +
  theme_void()
