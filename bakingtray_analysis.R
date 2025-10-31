library(plotly)
library(lubridate)
library(tidyverse)
library(sp) # spatial polygons 
library(sf)# sf is meant to replace sp
library(GGally)
source("utils/baking_tray_raisearea.R")
source("utils/bakingtray_visualize.R")
source("utils/visutils.R")
load('data_bakingtray.rda')

options("digits.secs"=6)

#########
## Data Aggregates
#########
# Person, Bun, OrderNumber,

Spo <- D %>% ungroup() %>% arrange(-rowID) %>% filter(measure=="VR", !is.na(bun), !is.na(x)) %>% 
  group_by(personID, bun) %>%
  summarize(
  group = group[which(rowID==max(rowID))],
  order_f = max(na.omit(bunorder_f)),
  travel = sum(travel_delta),
  x_start = x[which(rowID==min(rowID))],
  z_start = z[which(rowID==min(rowID))],
  x_end = x[which(rowID==max(rowID))],
  y_end = y[which(rowID==max(rowID))],
  z_end = z[which(rowID==max(rowID))],
  x_start_end_delta = abs(x_end - x_start),
  z_start_end_delta = abs(z_end - z_start),
  travel_euc = norm(c(x_start_end_delta, z_start_end_delta), type = "2"),
  straightness = travel_euc / travel,
  #rowID = max(rowID),
  ) %>% arrange(personID, order_f)
#Spo <- Spo %>% ungroup() %>%
#  mutate(travel_euc_max = max(travel_euc, na.rm=T),
#         travel_max = max(travel, na.rm=T))

#travel_n = scales::rescale(travel, from=c(0, travel_max), to=c(0,1)),
#travel_euc_n = scales::rescale(travel_euc, from=c(0, travel_euc_max), to=c(0,1)),
#straightness = travel_euc_n / travel_n)

#  summarize(
#    rowID = max(rowID),
#    group = group[which(rowID==max(rowID))],
#    travel_wb = dist(rbind(x,z),method="euclidian")[1],
#    x = x[which(rowID==max(rowID))],
#    y = y[which(rowID==max(rowID))],
#    z = z[which(rowID==max(rowID))],
#    x_start = x[which(rowID==min(rowID))],
#    z_start = x[which(rowID==min(rowID))],
#    travel_wb_euc = dist(rbind(c(x_start,x),c(z_start,z)), method="euclidian")[1],
#    travel_n_wb = scales::rescale(travel_wb, from=c(0, travel_wb_euc), to=c(0,1)),
#    straightness_wb = 1 / travel_n_wb,
#  ) %>%
#  select(personID, bun, travel_wb, travel_wb_euc, travel_n_wb, straightness_wb) %>%
#  right_join(Spo)

Sp <- D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  summarize(
    buns_left = sum(x < middle_x,na.rm=T),
    buns_right = sum(x > middle_x,na.rm=T),
    buns_total = buns_left+buns_right,
    buns_LR = (buns_right / buns_total - (buns_left / buns_total)),
    center_of_mass = sum(x, na.rm=T) / length(bun), # todo: represent as percentage.
    mean_x = mean(x,na.rm=T),
    mean_z = mean(z,na.rm=T),
    mean_ori_y = mean(head_ori_y, na.rm=T),
    sd_x = sd(x,na.rm=T),
    sd_z = sd(z,na.rm=T),
    #chull_x = paste(x[ c(chull(x,y),chull(x,y)[1]) ],  collapse=' '),
    #chull_y = paste(y[ c(chull(x,y),chull(x,y)[1]) ],  collapse=' '),
    # How much area is the complete baking tray? max area is 4
    bakingtray_area = st_area(st_polygon(list(matrix(c(-1,1, 1,1, 1,-1, -1,-1, -1,1),ncol=2,byrow=T)))),
    dispersion = Polygon( data.frame(x[ c(chull(x,z),chull(x,z)[1]) ], z[ c(chull(x,z),chull(x,z)[1])]) )@area,
    dispersionL = st_area(
      st_intersection(
      st_polygon(list(data.matrix(data.frame(x[ c(chull(x,z),chull(x,z)[1]) ], z[ c(chull(x,z),chull(x,z)[1])])))),
      st_polygon(list(matrix(c(-1,1, 0,1, 0,-1, -1,-1, -1,1),ncol=2,byrow=T)))
      )),
    dispersionR = st_area(
      st_intersection(
        st_polygon(list(data.matrix(data.frame(x[ c(chull(x,z),chull(x,z)[1]) ], z[ c(chull(x,z),chull(x,z)[1])])))),
        st_polygon(list(matrix(c(1,1, 0,1, 0,-1, 1,-1, 1,1),ncol=2,byrow=T)))
      )),
    dispersionLR = (dispersionR / dispersion - (dispersionL / dispersion))
    # todo represent as percentage (how much out of baking tray area is covered)
  )

Sp <- D %>% group_by(group, personID, measure) %>% filter(is.na(x)) %>%
  summarize(
    idle_duration = sum(duration)
  ) %>% right_join(Sp)

# idle_duration

# Summary of persons' convex hull
Sph <- D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  summarize(
    z = z[ c(chull(x,z),chull(x,z)[1])],
    hull_order = 1:length(z),
  ) %>% right_join(D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  summarize(
    x = x[ c(chull(x,z),chull(x,z)[1])],
    hull_order = 1:length(x)
  ))

# Summary of persons' convex hull - Left
Sph <- D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  summarize(
    z = z[ c(chull(x,z),chull(x,z)[1])],
    hull_order = 1:length(z),
  ) %>% right_join(D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
                     summarize(
                       x = x[ c(chull(x,z),chull(x,z)[1])],
                       hull_order = 1:length(x)
                     ))

# Summary of person's actions
Spa <- D %>% ungroup() %>% arrange(-rowID) %>% filter(measure=="VR", !is.na(bun), !is.na(x)) %>% 
  group_by(personID, bun_trail_actionID) %>%
  summarize(
    bun = unique(bun),
    group = group[which(rowID==max(rowID))],
    #travel = dist(rbind(x,z),method="euclidian")[1],
    travel = sum(travel_delta),
    x_start = x[which(rowID==min(rowID))],
    z_start = z[which(rowID==min(rowID))],
    x_end = x[which(rowID==max(rowID))],
    y_end = y[which(rowID==max(rowID))],
    z_end = z[which(rowID==max(rowID))],
    x_start_end_delta = abs(x_end - x_start),
    z_start_end_delta = abs(z_end - z_start),
    travel_euc = norm(c(x_start_end_delta, z_start_end_delta), type = "2"),
    #travel_euc = dist(rbind(c(x_start,x_end),c(z_start,z_end)), method="euclidian")[1],
    #travel_n = scales::rescale(travel, from=c(0, travel_euc), to=c(0,1)),
    straightness = travel_euc / travel,
    action_duration = sum(duration),
    action_durationL = sum(duration[which(x < 0.0)]),
    action_durationR = sum(duration[which(x > 0.0)]),
    action_valid = ifelse(action_duration > 0.5, T, F)
  )

# L/R action_duration action_durationLR (L / R)
# L/R action count

# Criteria 1: Hold the bun for more than 400ms
# Criteria 2: Travel the bun for more than 0.01m
# Criteria 3: Delta movements above 1cm


# Spp$poly[[1]]@coords

# Trajectory summaries to Participant Summaries
Sp <- D %>% group_by(group, personID, measure) %>% 
  summarize(
    travel_x = sum(x_delta),
    travel_xL = sum(x_delta[which(x < 0.0)]),
    travel_xR = sum(x_delta[which(x > 0.0)]),
    travel_xLR = (travel_xR / travel_x - (travel_xL / travel_x)),
    travel_z = sum(z_delta),
  ) %>% right_join(Sp)

Spa <- Spa %>% ungroup() %>% group_by(personID, bun) %>%
  filter(action_valid) %>%
  summarize(
    n_action_per_bun = length(unique(bun_trail_actionID))
  ) %>% right_join(Spa)

Sp <- Spa %>% ungroup() %>% group_by(personID) %>% filter(action_valid) %>%
  summarize(
    n_action_bun = length(unique(bun_trail_actionID)),
    straightness_action = mean(straightness),
    measure = "VR",
    n_action_per_bun = mean(n_action_per_bun),
    action_durationL = sum(action_durationL),
    action_durationR = sum(action_durationR),
    action_duration = sum(action_duration),
  ) %>% 
  mutate(action_durationLR = (action_durationR / action_duration - (action_durationL / action_duration))) %>%
  right_join (Sp)

# VR Specific trajectory measures
Sp <- Spo %>%
  summarize(
    straightness = mean(straightness),
    #straightness_wb = mean(straightness_wb),
    #travel = mean(travel_n),
    measure = "VR"
  ) %>% right_join(Sp)


# calculate convex hull overlap between VR/Conventional
Sp <- Sph %>% group_by(group,personID) %>%
  summarize(
    area_VR = st_area(
        st_polygon(list(data.matrix(data.frame(
          x[which(measure=="VR")],
          z[which(measure=="VR")])))),
      ),
    area_conv = st_area(
      st_polygon(list(data.matrix(data.frame(
        x[which(measure=="conventional")],
        z[which(measure=="conventional")])))),
    ),
    area_largest = ifelse(area_VR > area_conv, area_VR, area_conv),
    intersect_area = st_area(
      st_intersection(
        st_polygon(list(data.matrix(data.frame(
          x[which(measure=="conventional")],
          z[which(measure=="conventional")])))),
        st_polygon(list(data.matrix(data.frame(
          x[which(measure=="VR")],
          z[which(measure=="VR")])))),
      )),
    overlap_disp = intersect_area / area_largest,
    measure="VR",
  ) %>% select(personID, group, measure, overlap_disp) %>%
  right_join(Sp)

# Raised area data
#Sp <- Brsf %>% ungroup() %>% group_by(personID) %>% 
#  summarize(diff = st_difference(bun_geom[which(measure=="VR")],bun_geom[which(measure=="conventional")]),
#            area = st_area(diff),
#            area_full = st_area(bun_geom[which(measure=="VR")]),
#            overlap_VRConv_raised = 1- (area / area_full),
#            measure = "VR") %>%
#  as_tibble() %>% select(personID, measure, overlap_VRConv_raised) %>%
#  right_join(Sp)
Brsf <- baking_tray_raisearea(D, 0.28) # Raise to double size: 0.28 = 100 / 6.8cm * 2, see function.

# todo: convert to percentage (currently raising_area goes from 0 to 4)
Sp = Brsf %>% group_by(measure, personID) %>%
  rowwise() %>% mutate(raising_area = st_area(geometry)) %>% 
  as_tibble() %>% select(personID, measure, raising_area) %>%
  right_join(Sp)

Sp <- Brsf %>% ungroup() %>% group_by(personID) %>% 
  summarize(diff = st_difference(bun_geom[which(measure=="VR")],bun_geom[which(measure=="conventional")]),
            area = st_area(diff),
            area_full = st_area(bun_geom[which(measure=="VR")]),
            overlap_VRConv_raised = 1- (area / area_full),
            measure = "VR") %>%
  as_tibble() %>% select(personID, measure, overlap_VRConv_raised) %>%
  right_join(Sp)

# Non-raised area data
Bsf <- baking_tray_raisearea(D, 0.14) # Raise to double size: 0.28 = 100 / 6.8cm * 2, see function.

Sp <- Bsf %>% ungroup() %>% group_by(personID) %>% 
  summarize(diff = st_difference(bun_geom[which(measure=="VR")],bun_geom[which(measure=="conventional")]),
            area = st_area(diff),
            area_full = st_area(bun_geom[which(measure=="VR")]),
            overlap_VRConv = 1- (area / area_full), # Percentage overlap. 0% = zero overlap.
            measure = "VR") %>%
  as_tibble() %>% select(personID, measure, overlap_VRConv) %>%
  right_join(Sp)


# Group-level summaries 
Sg <- D %>% ungroup() %>% group_by(group, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  summarize(
    center_of_mass = sum(x, na.rm=T) / length(bun), # todo: represent as percentage.
    mean_x = mean(x,na.rm=T),
    mean_z = mean(z,na.rm=T),
    sd_x = sd(x,na.rm=T),
    sd_z = sd(z,na.rm=T),
    dispersion = Polygon( data.frame(x[ c(chull(x,z),chull(x,z)[1]) ], z[ c(chull(x,z),chull(x,z)[1])]) )@area,
    # todo represent as percentage (how much out of baking tray area is covered)
  )

Sg <- D %>% ungroup() %>% group_by(group, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  summarize(
    center_of_mass = sum(x, na.rm=T) / length(bun), # todo: represent as percentage.
    mean_x = mean(x,na.rm=T),
    mean_z = mean(z,na.rm=T),
    sd_x = sd(x,na.rm=T),
    sd_z = sd(z,na.rm=T),
    dispersion = Polygon( data.frame(x[ c(chull(x,z),chull(x,z)[1]) ], z[ c(chull(x,z),chull(x,z)[1])]) )@area,
    # todo represent as percentage (how much out of baking tray area is covered)
  )

Sg <- Sp %>% group_by(group, measure) %>% 
  summarize(
    mean_buns_left = mean(buns_left),
    mean_buns_right = mean(buns_right),
    mean_buns_total = mean(buns_total),
    mean_bunsLR = (mean_buns_right / mean_buns_total - (mean_buns_left / mean_buns_total)),
    mean_travel_x = mean(travel_x),
    mean_travel_xL = mean(travel_xL),
    mean_travel_xR = mean(travel_xR),
    mean_travel_xLR = (mean_travel_xR / mean_travel_x - (mean_travel_xL / mean_buns_total)),
    mean_travel_z = mean(travel_z),
    mean_ori_y = mean(mean_ori_y),
    idle_duration = mean(idle_duration),
    action_duration = mean(action_duration),
    action_durationL = mean(action_durationL),
    action_durationR = mean(action_durationR),
    action_durationLR = (mean_travel_xR / mean_travel_x - (mean_travel_xL / mean_buns_total)),
    n_action_bun = mean(n_action_bun),
    n_action_per_bun = mean(n_action_per_bun),
    straightness = mean(straightness),
    mean_dispersionL = mean(dispersionL),
    mean_dispersionR = mean(dispersionR),
    mean_dispersion = mean(dispersion),
    mean_dispersionLR = (mean_dispersionR / mean_dispersion - (mean_dispersionL / mean_dispersionR)),
    mean_raising_area = mean(raising_area),
  ) %>% right_join(Sg)

Sg <- Spo %>% group_by(group) %>%
  summarize(
    straightness = mean(straightness),
    #straightness_wb = mean(straightness_wb),
    #travel = mean(travel_n),
    measure = "VR"
  ) %>% right_join(Sg)

#############
# Summary of Features
#############

# Summary of features
Sf <- Sp %>% ungroup() %>%
  select(personID, group, measure,
         `Buns L/R` = buns_LR,
         `Mean H` = mean_x,
         `Mean V` = mean_z,
         `Dispersion` = dispersion,
         `Disp. L/R` = dispersionLR,
         `Raising Coef.` = raising_area,
         `Head Rot. L/R` = mean_ori_y,
         `Duration` = action_duration,
         `Duration L/R` = action_durationLR,
         `Travel H L/R` = travel_xLR,
         `Bun Actions` = n_action_bun,
         `Straightness` = straightness,
         `Travel H` = travel_x,
         `Travel V` = travel_z,
         `Straightness per Action` = straightness_action,
         `Actions Per Bun (n)` = n_action_per_bun,
         `Idle` = idle_duration,
         `Disp. Overlap` = overlap_disp,
         `Bun Overlap` = overlap_VRConv,
         `Raised Bun Overlap` = overlap_VRConv_raised,
         )


Sf <- Sf %>%
  pivot_longer(cols=-c(personID, group, measure),
                          names_to = "feature") %>%
  group_by(feature,measure) %>%
  mutate(cutoff = 1.645 * sd(value[group=="control"]),
         mean_control = mean(value[group=="control"]),
         cutoff_upper = mean_control + cutoff,
         cutoff_lower = mean_control - cutoff,
         predicted = ifelse(value > cutoff_upper, 1, 0),
         predicted = ifelse(value < cutoff_lower, 1, predicted))

Sf <- Sf %>% mutate(measure = ifelse(measure == 'conventional', 'Conventional',measure))

#############
# Normalize Features
#############
# Load minimum and maximum values for all features.
Sf <- Sf %>% left_join(read.csv("results_bakingtray/feature_minmax.csv", sep=";"))

# Features with no information uses the max/min values in the data.
Sf <- Sf %>% group_by(feature,measure) %>%
  mutate(max = ifelse(is.na(max), max(value,na.rm=T), max),
         min = ifelse(is.na(min), min(value,na.rm=T), min))

# create normalized "_n" values, means and cutoffs.
Sf <- Sf %>% group_by(feature,measure) %>%
  mutate(value_n =  scales::rescale(value, from=c(unique(min), unique(max)), to=c(-1,1)),
         value_n = ifelse(normalize, value_n, value),
         cutoff_n = 1.645 * sd(value_n[group=="control"]),
         mean_control_n = mean(value_n[group=="control"]),
         cutoff_upper_n = mean_control_n + cutoff_n,
         cutoff_lower_n = mean_control_n - cutoff_n,
         )

# todo: cutoff for raising area should only be in one direction since it's a coefficient?

#boundaries = tibble(feature = NA,min = NA,max = NA) %>%
  #add_row(feature = "straightness", min=0.0,max=-0.451,z=0.803, measure="VR")

# Shading..
# Blue Shading = Bias to the right
# Red Shading = Bias to the left

# Straightness = Straightness to the left/right?
# 

#############
# Filter Features
#############
included_vars = c('Buns L/R', 'Mean H', 'Mean V', 'Dispersion',
                  'Disp. L/R', 'Raising Coef.', 'Head Rot. L/R',
                  'Duration', 'Duration L/R', 'Travel H L/R', 'Bun Actions',
                  'Straightness')

conv_vars <- c('Disp. Overlap', 'Bun Overlap', 'Raised Bun Overlap')
Sf_conv <- Sf %>% filter(feature %in% conv_vars)


Sf <- Sf %>% filter(feature %in% included_vars)

#############
# Latex Table: VR - Conv comparison
#############

Sf_convtable <- Sf_conv %>%
  mutate(value_color = ifelse(value > cutoff_upper, "c1", "cn"),
         value_color = ifelse(value < cutoff_lower, "c0", value_color),
         value_color = ifelse(value > cutoff_upper & format != "LR", "cg", value_color),
         value_color = ifelse(value < cutoff_lower & format != "LR", "cg", value_color),
         value_p = format(round(value_n,2), nsmall = 2),
         value_p = ifelse(value_n > 0, paste0("\\hphantom{-}",value_p),value_p),
         value_p = ifelse(value > cutoff_upper, paste0("\\underline{",value_p,"}"), value_p),
         value_p = ifelse(value < cutoff_lower, paste0("\\underline{",value_p,"}"), value_p),
         value_p = gsub(" ", "", value_p, fixed = TRUE),
         value = paste0("\\cellcolor{ ",
                        value_color,
                        "}", value_p)) %>%
  rename(Participant = personID, Variable = feature)

# Add group measures
Sf_convtable <- Sf_conv %>% group_by(group, feature, measure) %>%
  summarize(value = mean(value),
            value_n = mean(value_n),
            mean_control = unique(mean_control),
            cutoff = unique(cutoff),
            cutoff_upper = unique(cutoff_upper),
            cutoff_lower = unique(cutoff_lower),
            format = unique(format)) %>% filter(measure == "VR") %>%
  mutate(Participant = paste0("\\\\ \\underline{",group,"}")) %>%
  ungroup() %>% right_join(Sf_convtable)

Sf_convtable <- Sf_convtable %>%
  select(Participant, group, Variable, value = value, measure) %>% 
  pivot_wider(names_from = Variable, values_from = value) %>% 
  filter(measure == "VR") %>% ungroup() %>% arrange(group) %>%
  mutate(Participant = as.character(Participant)) %>%
  select(-measure) %>% rename(PID = Participant)

Sf_convtable = Sf_convtable %>% group_by(group) %>%
  group_modify(~ add_row(PID=paste0("\\\\ \\underline{",.y,"}"),.before=0, .x)) %>%
  ungroup() %>% replace(is.na(.)," ") %>%
  select(-group)

paste(colnames(Sf_convtable), collapse=" & ")
message(paste(Sf_convtable %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))



#############
# Latex Table: Features
#############


Sf_table <- Sf %>%
  mutate(value_color = ifelse(value > cutoff_upper, "c1", "cn"),
         value_color = ifelse(value < cutoff_lower, "c0", value_color),
         value_color = ifelse(value > cutoff_upper & format != "LR", "cg", value_color),
         value_color = ifelse(value < cutoff_lower & format != "LR", "cg", value_color),
         value_p = format(round(value_n,2), nsmall = 2),
         value_p = ifelse(value_n > 0, paste0("\\hphantom{-}",value_p),value_p),
         value_p = ifelse(value > cutoff_upper, paste0("\\underline{",value_p,"}"), value_p),
         value_p = ifelse(value < cutoff_lower, paste0("\\underline{",value_p,"}"), value_p),
         value_p = gsub(" ", "", value_p, fixed = TRUE),
         value = paste0("\\cellcolor{ ",
                        value_color,
                        "}", value_p)) %>%
  rename(Participant = personID, Variable = feature)



# Use a grey to indicate features that do not relate specifically to left/right side bias.
# e.g. Straightness.

VR_only_features <- Sf %>% ungroup() %>% filter(VR_Only) %>% dplyr::distinct(feature) %>% pull(feature)

Sf_table1 <- Sf_table %>% filter(group=="patient") %>%
  select(Participant, value = value, measure) %>% 
  pivot_wider(names_from = Participant, values_from = value) %>% 
  mutate(Variable = ifelse(measure == "Conventional" & 
                          Variable %in% VR_only_features, NA, Variable)) %>%
  drop_na()

Sf_table2 <- Sf_table %>% filter(group=="control") %>%
  select(Participant, value = value, measure) %>% 
  pivot_wider(names_from = Participant, values_from = value) %>% 
  mutate(Variable = ifelse(measure == "Conventional" & 
                             Variable %in% VR_only_features, NA, Variable)) %>%
  drop_na()

Sf_table1 = Sf_table1 %>% group_by(measure) %>%
  group_modify(~ add_row(Variable=paste0("\\\\ \\underline{",.y,"}"),.before=0, .x)) %>%
  ungroup() %>% replace(is.na(.)," ") %>%
  select(-measure)

Sf_table2 = Sf_table2 %>% group_by(measure) %>%
  group_modify(~ add_row(Variable=paste0("\\\\ \\underline{",.y,"}"),.before=0, .x)) %>%
  ungroup() %>% replace(is.na(.)," ") %>%
  select(-measure) %>% mutate(` ` = '\\hphantom{-0.00}', `  ` = '\\hphantom{-0.00}')

paste(colnames(Sf_table1), collapse=" & ")
message(paste(Sf_table1 %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))

paste(colnames(Sf_table2), collapse=" & ")
message(paste(Sf_table2 %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))


#############
# Latex Table: Group Level Features
#############

# Summary of features
Sgf <- Sf %>% group_by(group, feature, measure) %>%
  summarize(value = mean(value),
            value_n = mean(value_n),
            mean_control = unique(mean_control),
            cutoff = unique(cutoff),
            cutoff_upper = unique(cutoff_upper),
            cutoff_lower = unique(cutoff_lower),
            format = unique(format))

Sgf_table <- Sgf %>%
  mutate(value_color = ifelse(value > cutoff_upper, "c1", "cn"),
         value_color = ifelse(value < cutoff_lower, "c0", value_color),
         value_color = ifelse(value > cutoff_upper & format != "LR", "cg", value_color),
         value_color = ifelse(value < cutoff_lower & format != "LR", "cg", value_color),
         value_p = format(round(value_n,2), nsmall = 2),
         value_p = ifelse(value > cutoff_upper, paste0("\\underline{",value_p,"}"), value_p),
         value_p = ifelse(value < cutoff_lower, paste0("\\underline{",value_p,"}"), value_p),
         value = paste0("\\cellcolor{ ",
                        value_color,
                        "}", value_p)) %>%
  rename(Group = group, Variable = feature)

Sgf_table <- Sgf_table %>%
  drop_na() %>%
  select(-value_color, -mean_control, -value_n, -value_p, -format, -starts_with("cutoff")) %>%
  pivot_wider(names_from = c(Group, measure), values_from = value) %>%
  rename(`Control (Conv.)` = control_Conventional, `Patient (Conv.)` = patient_Conventional,
         `Patient (VR)` = patient_VR, `Control (VR)` = control_VR)

Sgf_table <- Sgf_table %>%
  mutate(across(everything(), ~replace_na(.x, "-")))

Sgf_table <- Sgf_table %>% arrange(factor(Variable, levels = included_vars))

paste(colnames(Sgf_table), collapse=" & ")
message(paste(Sgf_table %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))

#############
# Latex Table: Participants
#############
cri = tibble(lv_buns = c(0, 2,5,8),
             lv_trx = c(70,42,37,0),
             lv_trz = c(70,24,20,0),
             lv_bm = c(0, 0.25, 0.5, 1),
             lv_disp = rev(c(0.0, 1.00, 2.00,3.30)),
             lv_com = c(0, 0.25, 0.5,1),
             colors = c("g3","g2", "g1", "g0"),
             lv_sdx = c(0.75,0.4,0.2,0),
             lv_sdz = c(0.75,0.4,0.2,0))

Sp_table <- Sp %>% 
  mutate(
    buns_left_c = t_color(abs(buns_left-8), cri$lv_buns, cri$colors),
    buns_right_c = t_color(abs(buns_right-8), cri$lv_buns, cri$colors),
    mean_x_c = t_color(abs(mean_x), cri$lv_bm, cri$colors),
    mean_z_c = t_color(abs(mean_z), cri$lv_bm, cri$colors),
    travel_x_c = t_color(abs(travel_x), cri$lv_trx, cri$colors),
    travel_z_c = t_color(abs(travel_z), cri$lv_trz, cri$colors),
    sd_x_c = t_color(abs(sd_x), cri$lv_sdx, cri$colors),
    sd_z_c = t_color(abs(sd_z), cri$lv_sdz, cri$colors),
    dispersion_c = t_color(abs(dispersion), cri$lv_disp, cri$colors),
    center_of_mass_c = t_color(abs(center_of_mass), cri$lv_com, cri$colors),
    center_of_mass = format(round(center_of_mass,2), nsmall = 2),
    buns_left = format(round(buns_left,0), nsmall = 0),
    buns_right = format(round(buns_right,0), nsmall = 0),
    mean_x = format(round(mean_x,2), nsmall = 2),
    mean_z = format(round(mean_z,2), nsmall = 2),
    travel_x = format(round(travel_x,2), nsmall = 2),
    travel_z = format(round(travel_z,2), nsmall = 2),
    sd_x = format(round(sd_x,2), nsmall = 2),
    sd_z = format(round(sd_z,2), nsmall = 2),
    dispersion = format(round(dispersion,2), nsmall = 2),
    buns_left = paste0("\\cellcolor{", buns_left_c, "}", buns_left),
    buns_right = paste0("\\cellcolor{", buns_right_c, "}", buns_right),
    mean_x = paste0("\\cellcolor{", mean_x_c, "}", mean_x),
    mean_z = paste0("\\cellcolor{", mean_z_c, "}", mean_z),
    travel_x = paste0("\\cellcolor{", travel_x_c, "}", travel_x),
    travel_z = paste0("\\cellcolor{", travel_z_c, "}", travel_z),
    sd_x = paste0("\\cellcolor{", sd_x_c, "}", sd_x),
    sd_z = paste0("\\cellcolor{", sd_z_c, "}", sd_z),
    center_of_mass = paste0("\\cellcolor{", center_of_mass_c, "}", center_of_mass),
    dispersion = paste0("\\cellcolor{", dispersion_c, "}", dispersion),
    buns_left_c = NULL, buns_right_c  = NULL, mean_x_c  = NULL,
    mean_z_c  = NULL, sd_x_c  = NULL, sd_z_c  = NULL, dispersion_c  = NULL,
    center_of_mass_c  = NULL, travel_x_c = NULL, travel_z_c = NULL,
    across(everything(), as.character))

Sp_table <- Sp_table %>%
  rename(`Buns Left (count)` = buns_left, `Buns Right (count)` = buns_right, `Mean Horizontal Pos.` = mean_x,
         `Mean Vertical Pos.` = mean_z, `SD Horizontal` = sd_x, `SD Vertical` = sd_z, `Dispersion` = dispersion,
         `Center of Mass` = center_of_mass,`Participant` = personID, `Travel Horizontal` = travel_x, `Travel Vertical` = travel_z)

Sp_table1 = Sp_table %>% filter(group == "patient") %>% pivot_longer(cols=-c(Participant, measure, group), names_to = "Variable") %>%
  pivot_wider(names_from = Participant, values_from = value)
Sp_table2 = Sp_table %>% filter(group == "control") %>% pivot_longer(cols=-c(Participant, measure, group), names_to = "Variable") %>%
  pivot_wider(names_from = Participant, values_from = value)
#Sp_table3 = Sp_table %>% filter(Participant %in% c(25:39)) %>% pivot_longer(cols=-c(Participant, measure), names_to = "Variable") %>%
#  pivot_wider(names_from = Participant, values_from = value)

Sp_table1 = Sp_table1 %>% group_by(measure) %>%
  group_modify(~ add_row(Variable=paste("\\underline{",.y,"}"),.before=0, .x)) %>%
  ungroup() %>% replace(is.na(.)," ") %>%
  select(-measure, -group)

Sp_table2 = Sp_table2 %>% group_by(measure) %>%
  group_modify(~ add_row(Variable=paste("\\underline{",.y,"}"),.before=0, .x)) %>%
  ungroup() %>% replace(is.na(.)," ") %>%
  select(-measure, -group)

#Sp_table3 = Sp_table3 %>% group_by(measure) %>%
#  group_modify(~ add_row(Variable=paste("\\underline{",.y,"}"),.before=0, .x)) %>%
#  ungroup() %>% replace(is.na(.)," ") %>%
#  select(-measure)

paste(colnames(Sp_table1), collapse=" & ")
message(paste(Sp_table1 %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))

paste(colnames(Sp_table2), collapse=" & ")
message(paste(Sp_table2 %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))

paste(colnames(Sp_table3), collapse=" & ")
message(paste(Sp_table3 %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))

St_table <- St %>% group_by(Condition) %>% select(Participant, PercNormalized, FrustNormalized, rate_trial, rate_feedback,
                                                  fishCaught, fishLost) %>%
  mutate(
    Condition = ifelse (Condition == "MF", "Mit. Failure", Condition),
    Condition = ifelse (Condition == "NO", "Ref. Condition", Condition),
    Condition = ifelse (Condition == "AS", "Aug. Success", Condition),
    Condition = ifelse (Condition == "IO", "Input Override", Condition),
    perc_c = t_color(PercNormalized, cri$lv_perc, cri$colors),
    frust_c = t_color(FrustNormalized, cri$lv_frust, cri$colors),
    rate_c = t_color(rate_trial, cri$lv_rate, cri$colors),
    feedback_c = t_color(rate_feedback, cri$lv_rate, cri$colors),
    fish_c = t_color(fishCaught, cri$lv_fish, cri$colors),
    lost_c = t_color(fishLost, cri$lv_lost, cri$colors),
    PercNormalized = format(round(PercNormalized,2), nsmall = 2),
    FrustNormalized = format(round(FrustNormalized,2), nsmall = 2),
    rate_trial = paste0(format(round(rate_trial * 100,0), nsmall = 0),"\\%"),
    rate_feedback = paste0(format(round(rate_feedback * 100, 0), nsmall = 0), "\\%"),
    PercNormalized = paste0("\\cellcolor{", perc_c, "}", PercNormalized),
    FrustNormalized = paste0("\\cellcolor{", frust_c, "}", FrustNormalized),
    rate_trial = paste0("\\cellcolor{", rate_c, "}", rate_trial),
    rate_feedback = paste0("\\cellcolor{", feedback_c, "}", rate_feedback),
    fishCaught = paste0("\\cellcolor{", fish_c, "}", fishCaught),
    fishLost = paste0("\\cellcolor{", lost_c, "}", fishLost),
    perc_c = NULL, frust_c = NULL, rate_c = NULL, feedback_c = NULL,
    lost_c = NULL, fish_c = NULL,
    across(everything(), as.character)) %>% arrange(Condition) %>%
  rename(`Perc. Control` = PercNormalized, `Frustration` = FrustNormalized, `MI Conv. Rate` = rate_trial,
         `Pos. Feedback` = rate_feedback, `Fish Caught` = fishCaught, `Fish Lost` = fishLost) %>%
  pivot_longer(cols=-c(Participant, Condition), names_to = "Variable") %>%
  pivot_wider(names_from = Participant, values_from = value)

St_table <- St_table %>% group_by(Condition) %>%
  group_modify(~ add_row(Variable=paste("\\underline{",.y,"}"),.before=0, .x)) %>%
  ungroup() %>% replace(is.na(.)," ") %>%
  select(-Condition)

paste(colnames(St_table), collapse=" & ")
writeLines(paste(St_table %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "), "table.txt")

#########
## Number of buns touching
#########

D %>% filter(measure=="VR") %>% filter(!bun_trail %in% c('Start')) %>% group_by(group,personID) %>%
  mutate(bun_lag = lag(bun)) %>% view()





#########
## Correlation Table
#########
# Correlation using ggally


cri = tibble(lv_cor = c(-1.25, -0.45,-0.2,0,0.1, 0.45,1),
             colors = c("g0","g0","g2","g4", "g4", "g2", "g0"))

# 1: Correlations between VR and non-VR
# code from museum:
#nfeature_cor <- cor(nfeature_wide)
#nfeature_cor[lower.tri(nfeature_cor)] <- NA
#xtable(nfeature_cor)

Sp_wide <- Sp %>% ungroup() %>% 
  group_by(group) %>%
  pivot_wider(names_from = measure, 
              values_from = c(buns_left,
                              buns_right,
                              center_of_mass,
                              mean_x,
                              mean_z,
                              travel_x,
                              travel_z,
                              sd_x,
                              sd_z,
                              dispersion)) %>% select(-personID, -group)
# Sanity check: Does the buns in VR and the buns in Conventional in terms of L/R
# for the controls actually correlate 99% ?

Sp_cor <- cor(Sp_wide, use="na.or.complete")
  

# VR vs Conventional only: filter out one in either side.
Sp_cor <- as.data.frame(Sp_cor) %>% tibble::rownames_to_column("VR") %>%
  select("VR", ends_with("conventional"))

Sp_cor <- as_tibble(Sp_cor) %>%
  filter(str_detect(VR, "VR")) %>%
  mutate(VR = ifelse(VR == "buns_left_VR", "Buns L", VR),
         VR = ifelse(VR == "buns_right_VR", "Buns R", VR),
         VR = ifelse(VR == "center_of_mass_VR", "COM", VR),
         VR = ifelse(VR == "mean_x_VR", "Mean H", VR),
         VR = ifelse(VR == "mean_z_VR", "Mean V", VR),
         VR = ifelse(VR == "sd_x_VR", "SD H", VR),
         VR = ifelse(VR == "sd_z_VR", "SD V", VR),
         VR = ifelse(VR == "dispersion_VR", "Disp.", VR),
         across(c(everything(),-VR),
                ~ paste0("\\cellcolor{",
                         t_color(.x, cri$lv_cor, cri$colors),
                         "}",
                         format(round(.x,2), nsmall = 2))
                )) %>%
  rename(`Buns L` = buns_left_conventional,
         `Buns R` = buns_right_conventional,
         `COM` = center_of_mass_conventional,
         `Mean H` = mean_x_conventional,
         `Mean V` = mean_z_conventional,
         `SD H` = sd_x_conventional,
         `SD V` = sd_z_conventional,
         `Disp.` = dispersion_conventional)

paste(colnames(Sp_cor), collapse=" & ")
message(paste(Sp_cor %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))

SpLonger<-pivot_longer(Sp,cols=4:13,names_to = "measures",values_to = "value")
SpLonger <- SpLonger %>% group_by(measures) %>% mutate(value=compositions::normalize(value))
SpLongerW<-pivot_wider(SpLonger,    names_from = measure, names_glue = "{measure}_{.value}")
#scatter plots
ggplot(SpLongerW, aes(conventional_value,VR_value,colour=group))+geom_point()+facet_wrap(vars(measures))

# Feature PersonID Measure
# ...
# ...
# ...

# 2: Correlations between measured features in VR.
Sp_cor <- cor(Sp %>% ungroup() %>% filter(measure == "conventional") %>% select(-group,-personID,-measure))

Sp_cor <- as.data.frame(Sp_cor) %>% tibble::rownames_to_column("VR")

Sp_cor <- as_tibble(Sp_cor) %>%
  mutate(
    VR = ifelse(VR == "buns_left", "Buns L", VR),
    VR = ifelse(VR == "buns_right", "Buns R", VR),
    VR = ifelse(VR == "center_of_mass", "COM", VR),
    VR = ifelse(VR == "mean_x", "Mean H", VR),
    VR = ifelse(VR == "mean_z", "Mean V", VR),
    VR = ifelse(VR == "sd_x", "SD H", VR),
    VR = ifelse(VR == "sd_z", "SD V", VR),
    VR = ifelse(VR == "dispersion", "Disp.", VR),
    across(c(everything(),-VR),
           ~ paste0("\\cellcolor{",
                    t_color(.x, cri$lv_cor, cri$colors),
                    "}",
                    format(round(.x,2), nsmall = 2))
    )) %>%
  rename(`Buns L` = buns_left,
         `Buns R` = buns_right,
         `COM` = center_of_mass,
         `Mean H` = mean_x,
         `Mean V` = mean_z,
         `SD H` = sd_x,
         `SD V` = sd_z,
         `Disp.` = dispersion)

paste(colnames(Sp_cor), collapse=" & ")
message(paste(Sp_cor %>% apply(.,1,paste,collapse=" & "), collapse=" \\\\ "))


#########
## Visualize Bun Raising Potential
#########


#mydata <- tibble(x = c (10, 20), z = c (1, 2))
#mysf <- mydata %>% st_as_sf(coords = c("x", "z"), crs = 0)

Bsf_VR <- Trsf
Bsf_VR <- Bsf %>% filter(measure == "VR") %>% select(-measure)
Bsf_Co <- Bsf %>% filter(measure == "conventional") %>% select(-measure)


f <- Bsf_VR %>%
  split(Bsf_VR$personID) %>%
  lapply(function(x) {
    plot_ly(data = x, color=I('black'), opacity=.5) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-1.11,y=-0.94,text=~personID))
  }) %>% 
  subplot(margin = 0, nrows = 5, heights=c(0.2,0.2,0.2,0.2,0.2), shareX=F, shareY=T) %>%
  layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T,
                      showticklabels=F),
         xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T,
                      showticklabels=F),
         showlegend=F)      


orca(f, "figures/baking-tray-bun-raising-VR.pdf", width=1300, height=750)

f <- Bsf_Co %>%
  split(Bsf_Co$personID) %>%
  lapply(function(x) {
    plot_ly(data = x, color=I('black'), opacity=.5) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-1.11,y=-0.94,text=~personID))
  }) %>% 
  subplot(margin = 0, nrows = 5, heights=c(0.2,0.2,0.2,0.2,0.2), shareX=F, shareY=T) %>%
  layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T,
                      showticklabels=F),
         xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T,
                      showticklabels=F),
         showlegend=F)      


orca(f, "figures/baking-tray-bun-raising-Co.pdf", width=1300, height=750)


#########
## Visualize movements in individual bun trays
#########

f <- D %>% 
  mutate(bun_end = ifelse(bun_trail == "End", bun, NA),
         x_end = ifelse(bun_trail == "End", x, NA),
         z_end = ifelse(bun_trail == "End", z, NA),
         text_pos_x = ifelse(bun_trail == "End", 1.35, NA),
         text_pos_y = ifelse(bun_trail == "End", -0.95, NA),
         text_personID = ifelse(bun_trail == "End", paste(personID,substr(group,1,1)), NA),
         bun_start = ifelse(bun_trail == "Start", bun, NA),
         x_start = ifelse(bun_trail == "Start", x, NA),
         z_start = ifelse(bun_trail == "Start", z, NA)) %>%
  filter(measure=="VR") %>% group_by(group, personID) %>% do(p = 
    plot_ly(name='lines', ., x = ~x, y = ~z, mode='lines', marker=list(size=12, opacity=0),color=I('grey'),  type='scatter') %>%
    add_trace(name='markers', ., x = ~x_end, y = ~z_end, mode='markers', type='scatter', symbol=I('o'),color=I('black'), marker=list(size=12, opacity=0.3)) %>%
    add_trace(name='text', ., x = ~x_end, y=~z_end, mode=~'text', color=I('black'), text=~bun_end, textfont=list(size=10)) %>%
    add_trace(name='text', ., x = ~text_pos_x, y=~text_pos_y, mode=~'text', color=I('black'), text=~text_personID, textfont=list(size=12)) %>%
    add_trace(name='markers', ., x = ~x_start, y = ~z_start, mode='markers', type='scatter', symbol=I('o'),color=I('black'), marker=list(size=12, opacity=0.3)) %>%
    add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
              y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
    layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                        linewidth = 1, showline = TRUE, mirror = T,
                        showticklabels=F),
           xaxis = list(range=c(-1.1,1.5), linecolor = toRGB("black"),
                        linewidth = 1, showline = TRUE, mirror = T,
                        showticklabels=F))
    
) %>%
  subplot(nrows = 9, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)

orca(f, "figures/baking-tray-trajectories-individual.pdf", width=950, height=1300)
save_image(f, "figures/baking-tray-trajectories-individual3.pdf", width=750, height=1300)



D %>% group_by(group, personID, measure) %>% arrange(time_cum) %>%
  do(
    p = plot_ly(name='markers', . %>% filter(bun_trail == "End"), x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
      add_trace(name='text', . %>% filter(bun_trail == "End"), x = ~x, y=~z, mode=~'text', color=I('black'), text=~bun, textfont=list(size=10)) %>%
      #add_trace(name='line', ., x = ~x, y=~z, mode='lines', line=list(width=0.95), color=I('black')) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-0.65,y=-0.85,text=~paste(personID,substr(group,1,1),substring(measure,1,2))))
    
  ) %>%
  subplot(nrows = 8, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)

#########
## Visualize All buns in one tray. (grouped by measure)
#########

D %>% filter(bun_trail == "End") %>% ungroup() %>% group_by(measure) %>%
  do(p = plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
  add_trace(name='text', ., x = ~x, y=~z, mode=~'text', color=I('black'), text=~bun, textfont=list(size=10)) %>%
  add_trace(name='refbuns', ., x=~xref, y =~zref, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
  add_trace(name='line', ., x = ~c(-1,1,1,-1,-1), y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
    layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                        linewidth = 1, showline = TRUE, mirror = T,
                        showticklabels=F),
           xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                        linewidth = 1, showline = TRUE, mirror = T,
                        showticklabels=F))) %>%
    subplot(margin=0.005, shareX=F, shareY=F) %>%
    layout(showlegend=F)


#########
## Visualize Single person trajectories
#########
f <- D %>% filter(personID==34, measure=="VR", bun == 2) %>% ungroup() %>% do(p = 
  plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
    add_trace(name='text', ., x = ~x, y=~z, mode=~'text', color=I('black'), text=~bun, textfont=list(size=10)) %>%
    add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
              y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
    layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                        linewidth = 1, showline = TRUE, mirror = T,
                        showticklabels=F),
           xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                        linewidth = 1, showline = TRUE, mirror = T,
                        showticklabels=F))
)
f$p

D %>% filter(personID==13, measure=="VR", bun==3) %>% ungroup() %>% group_by(bun_trail_actionID) %>%
  do(p = plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
       add_trace(name='text', ., x = ~x, y=~z, mode=~'text', color=I('black'), text=~bun_trail_actionID, textfont=list(size=10)) %>%
       add_trace(name='line', ., x = ~c(-1,1,1,-1,-1), y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
       layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                           linewidth = 1, showline = TRUE, mirror = T,
                           showticklabels=F),
              xaxis = list(range=c(-1.1,1.5), linecolor = toRGB("black"),
                           linewidth = 1, showline = TRUE, mirror = T,
                           showticklabels=F))) %>%
  subplot(margin=0.005, nrows = 6, shareX=F, shareY=F) %>%
  layout(showlegend=F)



#########
## Visualize All Trajectories
#########


f <- D %>% filter(personID==13) %>% ungroup() %>% do(p = 
       plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=18, opacity=0.3)) %>%
       add_trace(name='text', ., x = ~x, y=~z, mode=~'text', color=I('black'), text=~bunorder_f, textfont=list(size=16)) %>%
       add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                 y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
       add_trace(name='line', Spo, x = ~x, y=~z, mode='lines', line=list(width=0.95), color=I('black')) %>%
       layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                           linewidth = 1, showline = TRUE, mirror = T,
                           showticklabels=F),
              xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                           linewidth = 1, showline = TRUE, mirror = T,
                           showticklabels=F))
)
f$p


####
# VR Trays with correct order of placement.
####

f <- Spo %>% filter(personID==13) %>% ungroup() %>% do(p = 
     plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=18, opacity=0.3)) %>%
     add_trace(name='text', ., x = ~x, y=~z, mode=~'text', color=I('black'), text=~order_f, textfont=list(size=16)) %>%
       add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                 y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
     add_trace(name='line', Spo, x = ~x, y=~z, mode='lines', line=list(width=0.95), color=I('black')) %>%
       layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                           linewidth = 1, showline = TRUE, mirror = T,
                           showticklabels=F),
              xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                           linewidth = 1, showline = TRUE, mirror = T,
                           showticklabels=F))
)
f$p


####
# Scatter plots of VR data vs Conventional Data
####

# 1 for patient
# 1 for control
# 1 for X
# 1 for Y

D %>% filter(group=="control") %>%  ungroup() %>%
  mutate(x_vr = ifelse(measure=="VR", x, NA),
         x_conv = ifelse(measure=="conventional", x, NA)) %>%
  plot_ly(name='markers', ., x = ~x_vr, y = ~x_conv, mode='markers', type='scatter', symbol=I('o'), marker=list(size=24, opacity=0.3))


D_wide <- D %>% ungroup() %>% 
  filter(group=="control", bun_trail %in% c("End")) %>%
  pivot_wider(names_from = measure, 
              values_from = c(x,
                              z))


Sp_wide <- Sp %>% ungroup() %>% 
  pivot_wider(names_from = measure, 
              values_from = c(buns_left,
                              buns_right,
                              center_of_mass,
                              mean_x,
                              mean_z,
                              travel_x,
                              travel_z,
                              sd_x,
                              sd_z,
                              dispersion))

f <- Sp_wide %>% filter(group=="patient") %>% plot_ly(name=~group, ., x = ~mean_x_VR, color=I('black'),  y = ~mean_x_conventional, mode='markers',type='scatter',
                    symbol=I('o'), marker=list(size=14, opacity=0.3)) %>%
  add_trace(name='text', .,x = ~mean_x_VR, y=~mean_x_conventional,
            type='scatter', mode=~'text', text=~personID, textfont=list(size=10), showlegend=F) %>%
  layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         title = "Mean Horizontal Position (Patients)")

orca(f, "figures/scatter-correlation-mean-horizontal-patient.pdf", width=450, height=450)


f <- Sp_wide %>% filter(group=="control") %>% plot_ly(name=~group, ., x = ~mean_x_VR, color=I('black'),  y = ~mean_x_conventional, mode='markers',type='scatter',
                                                      symbol=I('o'), marker=list(size=14, opacity=0.3)) %>%
  add_trace(name='text', .,x = ~mean_x_VR, y=~mean_x_conventional,
            type='scatter', mode=~'text', text=~personID, textfont=list(size=10), showlegend=F) %>%
  layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         title = "Mean Horizontal Position (Control)")

orca(f, "figures/scatter-correlation-mean-horizontal-control.pdf", width=450, height=450)

f <- Sp_wide %>% filter(group=="patient") %>% plot_ly(name=~group, ., x = ~mean_z_VR, color=I('black'),  y = ~mean_z_conventional, mode='markers',type='scatter',
                                                      symbol=I('o'), marker=list(size=14, opacity=0.3)) %>%
  add_trace(name='text', .,x = ~mean_z_VR, y=~mean_z_conventional,
            type='scatter', mode=~'text', text=~personID, textfont=list(size=10), showlegend=F) %>%
  layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         title = "Mean Vertical Position (Patients)")

orca(f, "figures/scatter-correlation-mean-vertical-patient.pdf", width=450, height=450)

f <- Sp_wide %>% filter(group=="control") %>% plot_ly(name=~group, ., x = ~mean_z_VR, color=I('black'),  y = ~mean_z_conventional, mode='markers',type='scatter',
                                                      symbol=I('o'), marker=list(size=14, opacity=0.3)) %>%
  add_trace(name='text', .,x = ~mean_z_VR, y=~mean_z_conventional,
            type='scatter', mode=~'text', text=~personID, textfont=list(size=10), showlegend=F) %>%
  layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T),
         title = "Mean Vertical Position (Controls)")

orca(f, "figures/scatter-correlation-mean-vertical-control.pdf", width=450, height=450)

####
# VR Tray Bun Order for everyone
####

f <- Spo %>% ungroup() %>% group_by(group, personID) %>% arrange(order_f) %>%
  do(
    p = plot_ly(name='line', .,x = ~x, y=~z, mode='lines', type='scatter', line=list(width=0.95), color=I('black')) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
      add_trace(name='markers', ., x = ~x, y = ~z, mode='markers+lines', 
                marker=list(size=12, opacity=0.85, color='rgba(255,255,255,255)',line=list(color='rgb(0,0,0)',width=1))) %>%
      add_trace(name='text', .,x = ~x, y=~z, type='scatter', mode=~'text+lines', text=~bun, textfont=list(size=10),
                line=list(width=0)) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=~-0.82,y=~-0.85,text=~paste(personID,substr(group,1,1))))
    
  ) %>%
  subplot(nrows = 10, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)
f
orca(f, "figures/baking-tray-bun-order-grouped.pdf", width=750, height=1300)


####
# VR Tray Bun Order for everyone: Mark Buns lower than baking tray red
####
f <- Spo %>% ungroup() %>% group_by(group, personID) %>% 
  mutate(z_r = ifelse(y < -0.51, z,NA)) %>%
  filter (between(x, -1,1),between(y, -1,1)) %>%
  do(
    p = plot_ly(name='line', .,x = ~x, y=~z, mode='lines', type='scatter', line=list(width=0.95), color=I('black')) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
      add_trace(name='markers', ., x = ~x, y = ~z, mode='markers+lines', 
                marker=list(size=12, opacity=0.85, color='rgba(255,255,255,255)',line=list(color='rgb(0,0,0)',width=1))) %>%
      add_trace(name='markers', ., x = ~x, y = ~z_r, mode='markers+lines', 
                marker=list(size=12, opacity=0.85, color='rgba(255,0,0,255)',line=list(color='rgb(0,0,0)',width=1))) %>%
      add_trace(name='text', .,x = ~x, y=~z, type='scatter', mode=~'text+lines', text=~order_f, textfont=list(size=10),
                line=list(width=0)) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=~-0.82,y=~-0.85,text=~paste(personID,substr(group,1,1))))
    
  ) %>%
  subplot(nrows = 10, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)
f

####
# VR Tray Bun Order for everyone: Visualize Buns from X and Y 
####

f <- Spo %>% ungroup() %>% group_by(group, personID) %>% 
  filter (between(x, -1,1),between(y, -1,-0.5)) %>%
  do(
    p = plot_ly(name='line', .,x = ~x, y=~y, mode='lines', type='scatter', line=list(width=0.95), color=I('black')) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
      add_trace(name='line', ., x = ~c(-1,1),
                y=~c(-0.5,-0.5), mode='lines', line=list(width=1.95), color=I('red')) %>%
      add_trace(name='markers', ., x = ~x, y = ~y, mode='markers+lines', 
                marker=list(size=12, opacity=0.85, color='rgba(255,255,255,255)',line=list(color='rgb(0,0,0)',width=1))) %>%
      add_trace(name='text', .,x = ~x, y=~y, type='scatter', mode=~'text+lines', text=~order_f, textfont=list(size=10),
                line=list(width=0)) %>%
      layout(yaxis = list(range=c(-1.1,0.2), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=~-0.82,y=~-0.85,text=~paste(personID,substr(group,1,1))))
    
  ) %>%
  subplot(nrows = 10, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)
f



#########
## Visualize VR with Conventional Overlay for each person
#########

f <- D %>% group_by(group,personID) %>% filter(bun_trail %in% c("End")) %>% arrange(time_cum) %>%
  do(
    p = plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter',
                symbol=I('o'), color=I('grey40'), marker=list(size=12, opacity=0.45),  colors=c("white","grey40","grey40")) %>%
      add_trace(name='ovrelay', ., x = ~x, y=~z, mode=~'markers', symbol=I('circle'), color=~measure) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-0.65,y=-0.85,text=~paste(personID,substr(group,1,1))))
    
  ) %>%
  subplot(nrows = 10, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)

f
orca(f, "figures/baking-tray-vr-conventional-overlay.pdf", width=750, height=1300)


####
# Debug Baking Tray Trajectories
####
# Plot buns against time, to understand
D %>% group_by(group, personID) %>% filter(bun_trail %in% c("Start", "End"), measure=="VR") %>% arrange(time_cum) %>%
  do(
    p = plot_ly(name='markers', ., x = ~time_cum, y = ~bun, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
      add_trace(name='text', ., x = ~time_cum, y=~bun, mode=~'text', color=I('black'), text=~bun, textfont=list(size=10)) %>%
      layout(yaxis = list(linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=0.52,y=-0.3,text=~paste(personID,substr(group,1,1))))
    
  ) %>%
  subplot(nrows = 8, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)

plot_ly(name='markers', data = D %>% filter(personID == 1) %>% mutate(bunmid = paste0(bun,x,y)) %>% distinct(bunmid, .keep_all=T),
        x = ~time_cum, y = ~bun+x+y, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
  add_trace(name='text', data = D %>% filter(personID == 1) %>% mutate(bunmid = paste0(bun,x,y)) %>% distinct(bunmid, .keep_all=T),
            x = ~time_cum, y=~bun+x+y, mode=~'text', color=I('black'), text=~bun, textfont=list(size=10))



#########
## VR placement sequence (order which buns were placed)
## How to quantify the process
#########
D %>% group_by(group, personID) %>% filter(bun_trail == "End", !is.na(bun)) %>% arrange(time_cum) %>%
  summarize(order = paste(unique(bun), collapse=', ')) %>% view()

# Calculate a placement order from the above ^ to use to draw the line.

# Expected data stream: 
#"Bun Start" ... "data" ... "Bun End"

D %>% filter(personID==1) %>% arrange(time) %>% select(bun, time, x,y,z, bun_trail) %>% View()

#########
## Group Level Bun Final Positions
#########
f <- D %>% group_by(measure, group) %>% filter(bun_trail %in% c("End"), within_tray) %>% arrange(personID, time_cum) %>%
  do(
    p = subplot(
    #Histogram
    plot_ly(name='markers', ., x = ~x, type='histogram',  nbinsx = 40, color=I('grey60')) %>%
      layout(yaxis=list(visible=F,range=c(0,30),showticklabels=F),
             xaxis=list(visible=F,range=c(-1.05,1.05),showticklabels=F)),
    #Baking Tray
    plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter',
            symbol=I('o'), color=I('grey40'), marker=list(size=6, opacity=0.45),
            colors=c("white","grey40","grey40")) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', 
                marker=list(size=12, opacity=0.0), line=list(width=1.95),
                color=I('black')) %>%
      layout(showlegend=F, 
             yaxis = list(visible=T,title='',linecolor = toRGB("black"),
                          linewidth = 0, zeroline=F, showline = F, mirror = F,
                          showticklabels=F,range=c(-1.2,1.05)),
             xaxis = list(showgrid=T,visible=T,title='',linecolor = toRGB("black"),
                          linewidth = 0, showline = F, mirror = F,
                          showticklabels=F,range=c(-1.05,1.05)),
             annotations=list(showarrow=F,x=0.01,y=-1.17,text=~paste(measure,group))),
    nrows=2,shareX=T, heights = c(0.2,0.8),margin=0)    
  ) %>%
  subplot(nrows = 2, margin=0.008, shareX=F, shareY=F) %>%
  layout(showlegend=F)

f
orca(f, "figures/group_level_histogram_patient_control.pdf", width=450, height=450)


#########
## Bun Final Positions
#########
## Bun final position coordinates
## Verify final positions with the videos.
D %>% group_by(group, personID) %>% filter(bun_trail == "End") %>% arrange(time) %>%
  do(
    p = plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=12, opacity=0.3)) %>%
      add_trace(name='text', ., x = ~x, y=~z, mode=~'text', color=I('black'), text=~bun, textfont=list(size=10)) %>%
      add_trace(name='line', ., x = ~x, y=~z, mode='lines', line=list(width=0.95), color=I('black')) %>%
      layout(yaxis = list(range=c(-0.6,0.6), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-0.6,0.6), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-0.5,y=-0.4,text=~paste(personID, substr(group,1,1))))
  ) %>%
  subplot(nrows = 8, margin=0.01, shareX=F, shareY=F) %>%
  layout(showlegend=F)

D %>% filter(personID == 1, bun == 8) %>% arrange(time) %>%
  plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=24, opacity=0.3)) %>%
  add_trace(name='text', ., x = ~x, y=~z, mode=~'text', color=I('black'), text=~bun, textfont=list(size=20)) %>%
  add_trace(name='line', ., x = ~x, y=~z, mode='lines', line=list(width=0.95), color=I('black')) %>%
  add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
            y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
  layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T,
                      showticklabels=F),
         xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                      linewidth = 1, showline = TRUE, mirror = T,
                      showticklabels=F),
         annotations=list(showarrow=F,x=-0.5,y=-0.4,text=~paste(personID, substr(group,1,1))))


#########
## Bun by Bun: One person.
#########
f <- D %>% filter(personID == 14, measure == "VR", !is.na(bun)) %>% group_by(bun) %>% arrange(rowID) %>%
  do(
    p = plot_ly(name='markers', ., x = ~x, y = ~z, mode='markers', type='scatter', symbol=I('o'), marker=list(size=4, opacity=0.3)) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.95), color=I('black')) %>%
      add_trace(name='line', ., x = ~c(x[which(rowID==min(rowID))], x[which(rowID==max(rowID))]),
                y=~c(z[which(rowID==min(rowID))], z[which(rowID==max(rowID))]), mode='lines', line=list(width=1.1), color=I('red')) %>%
      add_trace(name='line', ., x = ~x, y=~z, mode='lines', line=list(width=0.95), color=I('black')) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.4), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-0.5,y=-0.4,text=~paste(bun, substr(group,1,1))))
  ) %>%
  subplot(nrows = 8, margin=0.01, shareX=F, shareY=F) %>%
  layout(showlegend=F)
f
orca(f, "figures/bun_trajectory_control10.pdf", width=750, height=1300)



#########
## Buns on Tray Convex Hull
#########
f <- Sph %>% group_by(group,personID) %>%
  do(
    p = plot_ly(name='markers', ., x = ~x, y = ~z, mode='lines', type='scatter', 
                line=list(width=1.65),  colors=c("grey70","grey40"), color=~measure) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.15), color=I('black')) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-0.65,y=-0.85,text=~paste(personID,substr(group,1,1))))
    
  ) %>%
  subplot(nrows = 10, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)

f
orca(f, "figures/baking-tray-vr-conventional-convex-hull.pdf", width=750, height=1300)


#########
## Buns travels..
#########
f <- Spa %>% group_by(group,personID) %>%
  do(
    p = plot_ly(name='markers', ., x = ~c(x_start,x_end), y = ~(z_start,z_end), mode='lines', type='scatter', 
                line=list(width=1.65),  colors=c("grey70","grey40"), color=toRGB("black")) %>%
      add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                y=~c(1,1, -1,-1,1), mode='lines', line=list(width=1.15), color=I('black')) %>%
      layout(yaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             xaxis = list(range=c(-1.1,1.1), linecolor = toRGB("black"),
                          linewidth = 1, showline = TRUE, mirror = T,
                          showticklabels=F),
             annotations=list(showarrow=F,x=-0.65,y=-0.85,text=~paste(personID,substr(group,1,1))))
    
  ) %>%
  subplot(nrows = 10, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)

f
orca(f, "figures/baking-tray-vr-conventional-convex-hull.pdf", width=750, height=1300)





#########
## VR Hand measures (based on bun trajectory?)
## Bun trajectories
#########



#########
## VR head movement measures
#########
f <- D %>% group_by(group, personID) %>% arrange(time) %>%
  do(p = plot_ly(name='markers', ., x = ~head_ori_y, color=I('black'), type='histogram') %>%
       add_annotations(
         text = ~unique(paste(personID,substr(group,1,1))),
         x = 0.05,
         y = 1,
         yref = "paper",
         xref = "paper",
         xanchor = "left",
         yanchor = "top",
         showarrow = FALSE,
         font = list(size = 10)
       )) %>%
  subplot(nrows = 8, margin=0.01, shareX=T, shareY=F) %>%
  layout(showlegend=F, xaxis = list(range=c(-1.1,1.1)))

f
orca(f, "figures/baking-tray-histograms.pdf", width=750, height=1300)

f <- D %>% group_by(group) %>% arrange(time) %>%
  do(p = plot_ly(name='markers', ., x = ~head_ori_y, color=I('black'), type='histogram') %>%
       add_annotations(
         text = ~unique(paste(group)),
         x = 0.5,
         y = 1,
         yref = "paper",
         xref = "paper",
         xanchor = "middle",
         yanchor = "top",
         showarrow = FALSE,
         font = list(size = 15)
       )) %>%
  subplot(nrows = 2, margin=0.01, shareX=T, shareY=F) %>%
  layout(showlegend=F, xaxis = list(range=c(-1.1,1.1)))

f
orca(f, "figures/baking-tray-histograms-group.pdf", width=750, height=1300)

#########
## Number of Bun moves
#########


#########
## Center of Mass x and z / Convex Hull
#########
# 38 and 39 is funny, might not be caught by spread measures - maybe inter distance?
library(ggpubr)

X.plot<-Sp_wide %>% ggplot(aes(x=(mean_x_conventional),y=(mean_x_VR),group=group))+stat_cor(aes(label = ..r.label..), label.x = -.50)+geom_smooth(se=FALSE,method=lm)+geom_point(colour="white",size=2)+xlim(-.75,.75)+geom_text(aes(label = personID),vjust = "inward", hjust = "inward")+facet_wrap(~group)

Z.plot<-Sp_wide %>% ggplot(aes(x=(mean_z_conventional),y=(mean_z_VR),group=group))+stat_cor(aes(label = ..r.label..), label.x = -.50)+geom_smooth(se=FALSE,method=lm)+geom_point(colour="white",size=2)+xlim(-.75,.75)+geom_text(aes(label = personID),vjust = "inward", hjust = "inward")+facet_wrap(~group)

ggarrange(X.plot, Z.plot,
            ncol = 1, nrow = 2)

## Bun moving time

## Hand controller orientation bias (horizontal axis) and binary diagnostics

## Head orientation bias (horizontal axis) and binary diagnostics


#########
## "Data Density": Buns on Tray Convex Hull
#########

f1 = featureDispersionPlot(Sph %>% ungroup() %>% filter(group =="patient", measure=="VR"), "patient vr")

f2 = featureDispersionPlot(Sph %>% ungroup() %>% filter(group =="patient", measure=="conventional"), "patient conv.")

f3 = featureDispersionPlot(Sph %>% ungroup() %>% filter(group =="control", measure=="conventional"), "control conv.")

f4 = featureDispersionPlot(Sph %>% ungroup() %>% filter(group =="control", measure=="VR"), "control vr")

f = subplot(f1, f4, f2, f3, nrows = 4, margin=0.005, shareX=F, shareY=T) %>%
  layout(showlegend=F)
f
orca(f, "figures/density_dispersion-convex-hull.pdf", width=366, height=684)

#########
## "Data Density": Buns on Tray Convex Hull L/R
#########

# Summary of persons' convex hull
Sph_L <- D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  mutate(x = ifelse(x > 0, 0, x)) %>%
  summarize(
    z = z[ c(chull(x,z),chull(x,z)[1])],
    hull_order = 1:length(z),
  ) %>% right_join(D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
                     mutate(x = ifelse(x > 0, 0, x)) %>%
                     summarize(
                       x = x[ c(chull(x,z),chull(x,z)[1])],
                       hull_order = 1:length(x)
                     ))

Sph_R <- D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
  mutate(x = ifelse(x < 0, 0, x)) %>%
  summarize(
    z = z[ c(chull(x,z),chull(x,z)[1])],
    hull_order = 1:length(z),
  ) %>% right_join(D %>% group_by(group, personID, measure) %>% filter(!is.na(x), bun_trail %in% c("End")) %>%
                     mutate(x = ifelse(x < 0, 0, x)) %>%
                     summarize(
                       x = x[ c(chull(x,z),chull(x,z)[1])],
                       hull_order = 1:length(x)
                     ))

f1 = featureDispersionPlot_LR(Sph_L %>% ungroup() %>% filter(group =="patient", measure=="VR"),
                              Sph_R %>% ungroup() %>% filter(group =="patient", measure=="VR"),
                              "patient vr")

f2 = featureDispersionPlot_LR(Sph_L %>% ungroup() %>% filter(group =="patient", measure=="conventional"),
                              Sph_R %>% ungroup() %>% filter(group =="patient", measure=="conventional"),
                              "patient conv.")

f3 = featureDispersionPlot_LR(Sph_L %>% ungroup() %>% filter(group =="control", measure=="conventional"),
                              Sph_R %>% ungroup() %>% filter(group =="control", measure=="conventional"),
                              "control conv.")

f4 = featureDispersionPlot_LR(Sph_L %>% ungroup() %>% filter(group =="control", measure=="VR"),
                              Sph_R %>% ungroup() %>% filter(group =="control", measure=="VR"),
                              "control vr")

f = subplot(f1, f4, f2, f3, nrows = 4, margin=0.005, shareX=F, shareY=F) %>%
  layout(showlegend=F)
f

orca(f, "figures/density_dispersionlr-convex-hull.pdf", width=366, height=684)

#########
## Feature spaces
#########
pdf("figures/feature_buns_lr.pdf", width=8.48, height=6, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Buns L/R",F)
dev.off()

pdf("figures/feature_mean_h.pdf", width=8.48, height=6, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Mean H",F)
dev.off()

pdf("figures/density_mean_h.pdf", width=3.48, height=3, useDingbats=FALSE)
featureDensityPlot(D %>% group_by(measure, group) %>% 
                     filter(bun_trail %in% c("End"), within_tray) %>% 
                     arrange(personID, time_cum), "x")
dev.off()

pdf("figures/density_mean_v.pdf", width=3.48, height=3, useDingbats=FALSE)
featureDensityPlot(D %>% group_by(measure, group) %>% 
                     filter(bun_trail %in% c("End"), within_tray) %>% 
                     arrange(personID, time_cum), "z")
dev.off()

pdf("figures/dispersion_global.pdf", width=3.48, height=3, useDingbats=FALSE)
featureDensityPlot(D %>% group_by(measure, group) %>% 
                     filter(bun_trail %in% c("End"), within_tray) %>% 
                     arrange(personID, time_cum), "x")
dev.off()

pdf("figures/feature_mean_v.pdf", width=8.48, height=6, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Mean V",F)
dev.off()

pdf("figures/feature_dispersion.pdf", width=8.48, height=6, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Dispersion",F)
dev.off()

pdf("figures/feature_disp_lr.pdf", width=8.48, height=6, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Disp. L/R",F)
dev.off()

pdf("figures/feature_raising_coef.pdf", width=8.48, height=6, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Raising Coef.",F)
dev.off()

pdf("figures/feature_headrotlr.pdf", width=8.48, height=3, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Head Rot. L/R",T)
dev.off()

pdf("figures/density_headrotlr.pdf", width=3.48, height=1.5, useDingbats=FALSE)
featureDensityPlotWithWeight(D %>% group_by(measure, group) %>% filter(measure=="VR") %>%
                     filter(bun_trail %in% c("End"), within_tray) %>% 
                     arrange(personID, time_cum), "head_ori_y", VROnly = T, weight="duration")
dev.off()

pdf("figures/feature_duration.pdf", width=8.48, height=3, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Duration",T)
dev.off()

# Missing plot for duration ?

pdf("figures/feature_durationlr.pdf", width=8.48, height=3, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Duration L/R",T)
dev.off()

pdf("figures/density_durationlr.pdf", width=3.48, height=1.5, useDingbats=FALSE)

featureDensityPlotWithWeight(D %>% group_by(measure, group) %>% filter(measure=="VR",!is.na(bun), !is.na(x)) %>%
                               filter(within_tray, !is.na(bun_trail_actionID)) %>% 
                               arrange(personID, time_cum), "x", VROnly = T, weight="duration")
dev.off()


pdf("figures/feature_travelhlr.pdf", width=8.48, height=3, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Travel H L/R",T)
dev.off()

pdf("figures/density_travelhlr.pdf", width=3.48, height=1.5, useDingbats=FALSE)

featureDensityPlotWithWeight(D %>% group_by(measure, group) %>% filter(measure=="VR",!is.na(bun), !is.na(x)) %>%
                               filter(within_tray, !is.na(bun_trail_actionID)) %>% 
                               arrange(personID, time_cum), "x", VROnly = T, weight="travel_delta")
dev.off()

# Add a "action_travel_weight" column by summing the travel made within each action.
D = D %>% group_by(measure, group, bun_trail_actionID) %>% filter(measure=="VR",!is.na(bun), !is.na(x)) %>%
  filter(within_tray, !is.na(bun_trail_actionID)) %>% 
  summarize(action_travel_weight = sum(abs(x_delta))) %>%
  right_join(D)

pdf("figures/feature_bunactions.pdf", width=8.48, height=3, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Bun Actions",T)
dev.off()

# Idea: somehow plot "each action", distributed on the baking tray.
pdf("figures/density_bunactions.pdf", width=8.48, height=3, useDingbats=FALSE)
featureDensityPlotWithWeight(D %>% group_by(measure, group) %>% filter(measure=="VR") %>%
                               filter(bun_trail_action %in% c("Action End"), within_tray) %>% 
                               arrange(personID, time_cum), "x", VROnly = T, weight="action_travel_weight")

dev.off()

pdf("figures/feature_straightness.pdf", width=8.48, height=3, useDingbats=FALSE)
featureAnalysisPlot(Sf, "Straightness",T)
dev.off()


pdf("figures/density_straightness.pdf", width=8.48, height=3, useDingbats=FALSE)



dev.off()
