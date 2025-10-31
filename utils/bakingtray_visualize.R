library(ggplot2)
library(ggbeeswarm)
library(tidyverse)

featureAnalysisPlot <- function(dataframe = NULL, featureName, VROnly = F) {
  
  dataframe <- dataframe %>% 
    mutate(group = paste(substr(group,1,1),substr(measure,1,3)),
           group = as.factor(group),
           value_r = plyr::round_any(value_n,0.15)) %>%
    filter(feature==featureName) %>% ungroup() %>% group_by(group,measure,value_r) %>% 
    mutate(n_person = paste0("(",length(personID),"p)"),
           n_size = 1 + (length(personID) / 39),
           n_size = ifelse(length(personID) > 3, n_size, 1),
           pID_n = ifelse(length(personID) > 3, n_person, NA),
           personID = as.character(personID),
           pID_n = ifelse(is.na(pID_n), personID, pID_n),
           pID_n = ifelse(!is.na(lag(pID_n)) & length(personID) > 3, NA, pID_n)
    ) %>% drop_na(pID_n) #%>% group_by(group,measure,value) %>% summarize(p = paste(pID_n,collapse=" "))
  
  
  #group = dataframe %>% group_by(group) %>% slice(1) %>% pull(group)
  featureName = dataframe %>% ungroup() %>% slice(1) %>% pull(feature)
  mean = dataframe %>% ungroup() %>% slice(1) %>% pull(mean_control_n)
  #cutoff2 = dataframe %>% ungroup() %>% slice(1) %>% pull(cutoff)
  cutoff_con = dataframe[dataframe$measure=="Conventional",]$cutoff_n[1]
  cutoff_vr = dataframe[dataframe$measure=="VR",]$cutoff_n[1]
  mean_con = dataframe[dataframe$measure=="Conventional",]$mean_control_n[1]
  mean_vr = dataframe[dataframe$measure=="VR",]$mean_control_n[1]
  
  
  if(VROnly){
    dataframe = dataframe %>% filter(measure == "VR")
    
    print(ggplot(dataframe, aes_string(x = deparse(substitute(group)), 
                                       y = deparse(substitute(value_n)), 
                                       group = deparse(substitute(group)), 
                                       size = deparse(substitute(2.5 * n_size)),
                                       colour = deparse(substitute(group)), 
                                       fill = deparse(substitute(group)))) + ylim(-1,1) +
            scale_size_continuous(range = c(6.5, 13)) +
            geom_beeswarm(cex = 6.5, shape = 21, dodge.width = 0.55, corral = "wrap", corral.width = 30) +
            scale_fill_manual(values = c("black", "black", "black", "black")) +
            geom_segment(aes(x = 0, y = mean_vr + cutoff_vr, xend = 2.6, yend=mean_vr + cutoff_vr), size=0.5, colour="red",alpha=.5) +
            geom_segment(aes(x = 0, y = mean_vr - cutoff_vr, xend = 2.6, yend=mean_vr - cutoff_vr), size=0.5, colour="red",alpha=.5) +
            geom_beeswarm(cex = 6.5, shape = 21, dodge.width = 0.55, corral = "wrap", corral.width = 30) +
            geom_text(aes(label = pID_n), size=3.5, color = "white", position = position_beeswarm(cex = 6.5)) +
            #geom_hline(aes(yintercept = mean + cutoff), colour="red",alpha=.5) +
            #geom_hline(aes(yintercept = mean - cutoff), colour="red",alpha=.5) +
            # geom_jitter(size = 9, shape = 21, color = "black", position = position_jitter(seed = seed)) +
            # geom_text(aes(label = personID), position = position_jitter(seed = seed)) +
            theme_bw() + coord_flip() +
            xlab(" ") +
            ylab(" ") +
            theme(legend.position = "none") +
            scale_color_manual(values = c("grey50", "#000000","grey50", "#000000")) 
          #scale_x_discrete(expand = c(0.001,0.001))
          # + scale_y_continuous(limits = c(-1, 1))
    )
  } else {
    print(ggplot(dataframe, aes_string(x = deparse(substitute(group)), 
                                       y = deparse(substitute(value_n)), 
                                       group = deparse(substitute(group)), 
                                       size = deparse(substitute(2.5 * n_size)),
                                       colour = deparse(substitute(group)), 
                                       fill = deparse(substitute(group)))) + ylim(-1,1) +
            scale_size_continuous(range = c(6.5, 13)) +
            geom_beeswarm(cex = 6.5, shape = 21, dodge.width = 0.55, corral = "wrap", corral.width = 30) +
            scale_fill_manual(values = c("black", "black", "black", "black")) +
            geom_segment(aes(x = 2.5, y = mean_vr + cutoff_vr, xend = 5, yend=mean_vr + cutoff_vr), size=0.5, colour="red",alpha=.5) +
            geom_segment(aes(x = 2.5, y = mean_vr - cutoff_vr, xend = 5, yend=mean_vr - cutoff_vr), size=0.5, colour="red",alpha=.5) +
            geom_segment(aes(x = 0, y = mean_con + cutoff_con, xend = 2.5, yend=mean_con + cutoff_con), size=0.5, colour="red",alpha=.5) +
            geom_segment(aes(x = 0, y = mean_con - cutoff_con, xend = 2.5, yend=mean_con - cutoff_con), size=0.5, colour="red",alpha=.5) +
            geom_vline(aes(xintercept = 2.5), colour="black",alpha=.5) +
            geom_beeswarm(cex = 6.5, shape = 21, dodge.width = 0.55, corral = "wrap", corral.width = 30) +
            geom_text(aes(label = pID_n), size=3.5, color = "white", position = position_beeswarm(cex = 6.5)) +
            #geom_hline(aes(yintercept = mean + cutoff), colour="red",alpha=.5) +
            #geom_hline(aes(yintercept = mean - cutoff), colour="red",alpha=.5) +
            # geom_jitter(size = 9, shape = 21, color = "black", position = position_jitter(seed = seed)) +
            # geom_text(aes(label = personID), position = position_jitter(seed = seed)) +
            theme_bw() + coord_flip() +
            xlab(" ") +
            ylab(" ") +
            theme(axis.text.x=element_text(size=8)) + 
            theme(axis.title.x=element_text(size=8)) + 
            theme(axis.title.y=element_blank()) +
            theme(legend.position = "none") +
            scale_color_manual(values = c("grey50", "#000000","grey50", "#000000")) +
            theme(legend.position = "none",
                  plot.margin = margin(t = 0,
                                       r = 0,
                                       b = 0, 
                                       l = 0))
    )
  }
}

featureDensityPlot <- function(dataframe = NULL, featureName, VROnly = F) {

  
  Ddx <- dataframe %>% group_by(measure, group) %>% 
    mutate(group = paste(substr(group,1,1),substr(measure,1,3)),
           group = as.factor(group))
  
  the_feature = Ddx %>% ungroup() %>% select(featureName)
  
  the_feature = unlist(the_feature)
  
  Ddx = Ddx %>% bind_cols(feature = the_feature)
  
  Ddx_mean <- Ddx %>% group_by(group) %>% summarize(mean = mean(feature))
  

  
  print(ggplot(Ddx, aes_string(x=deparse(substitute(feature)),
                               group = deparse(substitute(group)))) + 
          geom_rect(fill="white", xmin = -Inf, xmax = Inf,
                    ymin = -Inf, ymax = Inf, alpha = 0.3) +
          geom_density(aes(x=feature, y=..scaled..), alpha=1/2) +
          geom_vline(aes(xintercept=0),linetype="solid", color="grey80")+
          geom_vline(data = Ddx_mean, aes(xintercept = mean),linetype="dotted")+
          facet_grid(rows=group~.) + theme_bw() +
          scale_x_continuous(breaks=c(-1,0,1), labels=c("Left", " ", "Right"), limits=c(-1,1)) +
          #scale_y_continuous(labels = function(x) paste0(x, "k")) +
          #geom_vline(data=dataLine,aes(xintercept = world_gaze_mean_x),size=1,color='black',linetype="dotted", lty=31)+
          ylab(" ")+ xlab("Bun placement on tray")+
          theme(strip.background =element_rect(fill="white"),
                axis.text.y=element_blank(),
                legend.position = "none") +
          theme(plot.margin = margin(t = 48, r = 2, b = 0, l = 4, unit = "pt")) +
          theme(strip.background =element_blank()) +
          theme(text=element_text(size=10)) + 
          theme(axis.text.x=element_text(size=8)) + 
          theme(axis.text.y= element_blank()) + 
          theme(axis.title.x=element_text(size=8)) + 
          theme(axis.title.y=element_blank()) +
          theme(axis.ticks.y = element_blank()) +
          theme(strip.text = element_text(size = 8, vjust=-1.5), #-7.9
                panel.margin.y = unit(-1, "pt"), #-8
                panel.margin.x = unit(2, "pt")) +
          theme(legend.position = "none") +
          xlab(" ") +
          ylab(" ") +
          theme(legend.position = "none",
                plot.margin = margin(t = 0,
                                     r = 0,
                                     b = 0, 
                                     l = 0))
  )
  
}

featureDensityPlotWithWeight <- function(dataframe = NULL, featureName, VROnly = F, weightVar) {
  
  
  Ddx <- dataframe %>% group_by(measure, group) %>% 
    mutate(group = paste(substr(group,1,1),substr(measure,1,3)),
           group = as.factor(group))
  
  the_feature = Ddx %>% ungroup() %>% select(featureName)
  the_weight = Ddx %>% ungroup() %>% select(weightVar)
  
  the_feature = unlist(the_feature)
  the_weight = unlist(the_weight)
  
  Ddx = Ddx %>% bind_cols(feature = the_feature, varWeight = the_weight)
  
  Ddx_mean <- Ddx %>% group_by(group) %>% summarize(mean = mean(feature))
  
  
  
  print(ggplot(Ddx, aes_string(x=deparse(substitute(feature)),
                               group = deparse(substitute(group)))) + 
          geom_rect(fill="white", xmin = -Inf, xmax = Inf,
                    ymin = -Inf, ymax = Inf, alpha = 0.3) +
          geom_density(aes(x=feature, y=..scaled.., weight=varWeight), alpha=1/2) +
          geom_vline(aes(xintercept=0),linetype="solid", color="grey80")+
          geom_vline(data = Ddx_mean, aes(xintercept = mean),linetype="dotted")+
          facet_grid(rows=group~.) + theme_bw() +
          scale_x_continuous(breaks=c(-1,0,1), labels=c("Left", " ", "Right"), limits=c(-1,1)) +
          #scale_y_continuous(labels = function(x) paste0(x, "k")) +
          #geom_vline(data=dataLine,aes(xintercept = world_gaze_mean_x),size=1,color='black',linetype="dotted", lty=31)+
          ylab(" ")+ xlab("Bun placement on tray")+
          theme(strip.background =element_rect(fill="white"),
                axis.text.y=element_blank(),
                legend.position = "none") +
          theme(plot.margin = margin(t = 48, r = 2, b = 0, l = 4, unit = "pt")) +
          theme(strip.background =element_blank()) +
          theme(text=element_text(size=10)) + 
          theme(axis.text.x=element_text(size=8)) + 
          theme(axis.text.y= element_blank()) + 
          theme(axis.title.x=element_text(size=8)) + 
          theme(axis.title.y=element_blank()) +
          theme(axis.ticks.y = element_blank()) +
          theme(strip.text = element_text(size = 8, vjust=-1.5), #-7.9
                panel.margin.y = unit(-1, "pt"), #-8
                panel.margin.x = unit(2, "pt")) +
          theme(legend.position = "none") +
          xlab(" ") +
          ylab(" ") +
          theme(legend.position = "none",
                plot.margin = margin(t = 0,
                                     r = 0,
                                     b = 0, 
                                     l = 0))
  )
  
}


featureDispersionPlot <- function(Sph = NULL, ftext = "") {
  return(plot_ly(name='markers', Sph, x = ~x, y = ~z, mode='lines', type='scatter', 
                line=list(width=1.65),  fillcolor='rgba(180,100,100,0.05)', fill="toself", colors=c('rgba(140,140,140,0.4)'), color=~as.character(personID)) %>%
          add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                    y=~c(1,1, -1,-1,1), fill=NULL, mode='lines', line=list(width=1.15), color=I('black')) %>%
          layout(showlegend=F, yaxis = list(side="right", title=ftext, range=c(-1.0,1.0), linecolor = toRGB("black"),
                                            linewidth = 1, showline = TRUE, mirror = T,
                                            showticklabels=F),
                 xaxis = list(title="", range=c(-1.0,1.0), linecolor = toRGB("black"),
                              linewidth = 1, showline = TRUE, mirror = T,
                              showticklabels=F)))
}

featureDispersionPlot_LR <- function(SphL = NULL, SphR = NULL, ftext = "") {
  return(plot_ly(name='markers', x = SphL$x, y = SphL$z, mode='lines', type='scatter', 
                 line=list(width=1.65),  fillcolor='rgba(100,100,180,0.05)', fill="toself", colors=c('rgba(140,140,140,0.4)'), color=as.character(SphL$personID)) %>%
           add_trace(name='markers2', x = SphR$x, y = SphR$z, mode='lines', type='scatter', 
                     line=list(width=1.65),  fillcolor='rgba(180,100,100,0.05)', fill="toself", colors=c('rgba(140,140,140,0.4)'), color=as.character(SphR$personID)) %>%
           add_trace(name='line', ., x = ~c(-1,1,1,-1,-1),
                     y=~c(1,1, -1,-1,1), fill=NULL, mode='lines', line=list(width=1.15), color=I('black')) %>%
           layout(showlegend=F, yaxis = list(side="right", title=ftext, range=c(-1.0,1.0), linecolor = toRGB("black"),
                                             linewidth = 1, showline = TRUE, mirror = T,
                                             showticklabels=F),
                  xaxis = list(title="", range=c(-1.0,1.0), linecolor = toRGB("black"),
                               linewidth = 1, showline = TRUE, mirror = T,
                               showticklabels=F)))
}


# ControlSD <-sd(psummaries[psummaries$group == "control", ]$Eye_N_FixCount)
# p  = featureAnalysisPlot(psummaries %>% filter(!is.na(group)), group, Eye_N_FixCount, ControlMean, 3, 2,ControlSD)


# We should 
#p <- featureAnalysisPlot(Sf %>% 
#                           mutate(group = paste(substr(group,1,1),substr(measure,1,3)),
#                                  group = as.factor(group)) %>%
#                           filter(feature=="Buns L/R", measure=="VR"), 3, 2)

Sf_t <- Sf %>% 
  mutate(group = paste(substr(group,1,1),substr(measure,1,3)),
         group = as.factor(group)) %>%
  filter(feature=="Buns L/R") %>% ungroup()

featureDensityPlot(D %>% group_by(measure, group) %>% 
                     filter(bun_trail %in% c("End"), within_tray) %>% 
                     arrange(personID, time_cum),
                   "x")

p2 = ggplot(data=Ddx, aes(x=feature)) + 
  geom_rect(fill="white", xmin = -Inf, xmax = Inf,
            ymin = -Inf, ymax = Inf, alpha = 0.3) +
  geom_density(aes(x=feature, y=..scaled..), alpha=1/2) + 
  geom_vline(aes(xintercept=0),linetype="solid", color="grey80")+
  geom_vline(data = Ddx_mean, aes(xintercept = mean),linetype="dotted")+
  facet_grid(rows=deparse(substitute(group))~.) + theme_bw() +
  scale_x_continuous(breaks=c(-1,0,1), labels=c("Left", " ", "Right"), limits=c(-1,1)) +
  #scale_y_continuous(labels = function(x) paste0(x, "k")) +
  #geom_vline(data=dataLine,aes(xintercept = world_gaze_mean_x),size=1,color='black',linetype="dotted", lty=31)+
  ylab(" ")+ xlab("Bun placement on tray")+
  theme(strip.background =element_rect(fill="white"),
        axis.text.y=element_blank(),
        legend.position = "none") +
  theme(plot.margin = margin(t = 48, r = 2, b = 0, l = 4, unit = "pt")) +
  theme(strip.background =element_blank()) +
  theme(text=element_text(size=10)) + 
  theme(axis.text.x=element_text(size=8)) + 
  theme(axis.text.y= element_blank()) + 
  theme(axis.title.x=element_text(size=8)) + 
  theme(axis.title.y=element_text(size=8)) +
  theme(axis.ticks.y = element_blank()) +
  theme(strip.text = element_text(size = 8, vjust=-1.5), #-7.9
        panel.margin.y = unit(-1, "pt"), #-8
        panel.margin.x = unit(2, "pt")) +
  theme(legend.position = "none")




p <- featureAnalysisPlot(Sf %>% 
                           mutate(group = paste(substr(group,1,1),substr(measure,1,3)),
                                  group = as.factor(group)) %>%
                           filter(feature=="Buns L/R") %>% ungroup(), 3, 2)

p + 
  ylab("Buns L/R (normalized)")+
  xlab(" ") +
  theme(strip.background = element_rect(fill = "white")) +
  theme(axis.text.y = element_blank()) +
  theme(legend.position = "top") +
  guides(color=guide_legend(title=" ")) + # hide "factor(obj_id)" title
  theme(plot.margin = margin(t = 16, r = 0, b = 0, l = 0, unit = "pt")) +
  theme(strip.background =element_blank()) +
  theme(text=element_text(size=10)) + 
  theme(axis.text.x=element_text(size=8)) + 
  theme(axis.title.x=element_text(size=8)) + 
  theme(axis.text.y=element_text(size=8, angle = 90)) + 
  theme(axis.ticks.y = element_blank()) +
  theme(strip.text = element_text(size = 8, vjust=-1.5), #-7.9
        panel.margin.y = unit(-8, "pt"), #-8
        panel.margin.x = unit(2, "pt")) +
  theme(legend.position = "none")
#D %>% ungroup() %>% filter(feature=="Buns L/R") %>% view()
#  ggplot(aes(x =(value),y = ..count../1000))

#pdf("figures/feature_fixation_time.pdf", width=8.48, height=3, useDingbats=FALSE)
#ggarrange(p,p2, ncol=2, nrow=1, widths=c(1.5,1))
#dev.off()

