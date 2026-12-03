
# ============ 3. AUC over time | Resolution time | All write-off models ============

# --- 1 Preliminaries
### NOTE: Using custom AUC_overTime() function for each write-off risk models

# - Create a variable for last date in each default spell
datCredit[, `:=`(DefSpell_Min_Date=min(Date),
                 DefSpell_Max_Date=max(Date)),by=.(DefSpell_Key)]

# - Create a numeric version of the target
datCredit[, DefSpell_Event2_Num:=as.numeric(DefSpell_Event2)]

# - Calculate AUCs by default cohort start time
BasAUC_start <- AUC_overTime(datCredit, "DefSpell_Min_Date", "DefSpell_Event2_Num", "CIF_res_bas")
AdvAUC_start <- AUC_overTime(datCredit, "DefSpell_Min_Date", "DefSpell_Event2_Num", "CIF_res_adv")
LRAUC_start <- AUC_overTime(datCredit, "DefSpell_Min_Date", "DefSpell_Event2_Num", "CIF_res_classic")
STAUC_start <- AUC_overTime(datCredit, "DefSpell_Min_Date", "DefSpell_Event2_Num", "CIF_res_survtree")
MAUC_start <- AUC_overTime(datCredit, "DefSpell_Min_Date", "DefSpell_Event2_Num", "CIF_res_mult")
MTAUC_start <- AUC_overTime(datCredit, "DefSpell_Min_Date", "DefSpell_Event2_Num", "CIF_res_mult_survtree")

# - Calculate AUCs by default cohort STOP time
BasAUC_stop <- AUC_overTime(datCredit, "DefSpell_Max_Date", "DefSpell_Event2_Num", "CIF_res_bas")
AdvAUC_stop <- AUC_overTime(datCredit, "DefSpell_Max_Date", "DefSpell_Event2_Num", "CIF_res_adv")
LRAUC_stop <- AUC_overTime(datCredit, "DefSpell_Max_Date", "DefSpell_Event2_Num", "CIF_res_classic")
STAUC_stop <- AUC_overTime(datCredit, "DefSpell_Max_Date", "DefSpell_Event2_Num", "CIF_res_survtree")
MAUC_stop <- AUC_overTime(datCredit, "DefSpell_Max_Date", "DefSpell_Event2_Num", "CIF_res_mult")
MTAUC_stop <- AUC_overTime(datCredit, "DefSpell_Max_Date", "DefSpell_Event2_Num", "CIF_res_mult_survtree")


# --- 2 Prepare datasets for graphing
# - Convert values to percentages
# Basic model
BasAUC_start[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
BasAUC_stop[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
# Advanced model
AdvAUC_start[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
AdvAUC_stop[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
# Classical model
LRAUC_start[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
LRAUC_stop[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
# Survival tree
STAUC_start[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
STAUC_stop[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
# Multinomial model
MAUC_start[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
MAUC_stop[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
# Multinomial survival model
MTAUC_start[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]
MTAUC_stop[,`:=`(AUC_Val=AUC_Val/100, AUC_LowerCI=AUC_LowerCI/100, AUC_UpperCI=AUC_UpperCI/100)]

# - Add label to differentiate in plotting
BasAUC_start[,Dataset:="A"]; BasAUC_stop[,Dataset:="A"]
AdvAUC_start[,Dataset:="B"]; AdvAUC_stop[,Dataset:="B"]
LRAUC_start[,Dataset:="C"]; LRAUC_stop[,Dataset:="C"]
STAUC_start[,Dataset:="D"]; STAUC_stop[,Dataset:="D"]
MAUC_start[,Dataset:="E"]; MAUC_stop[,Dataset:="E"]
MTAUC_start[,Dataset:="F"]; MTAUC_stop[,Dataset:="F"]


# --- 3 Create AUC over-time graph | Default cohort start time
# - Create final dataset for ggplot
datPlot <- rbind(BasAUC_start, AdvAUC_start, LRAUC_start,
                 STAUC_start, MAUC_start, MTAUC_start)

# - Annotation parameters
# Location of annotations
start_y <- 0.65; space <- 0.025
y_vals <- c(start_y,start_y-space*1:5)
# Creating an annotation dataset for easier annotations
datAnnotate <- data.table(MeanAUC=NULL, Dataset=c("A", "B", "C", "D", "E", "F"),
                          x=rep(as.Date("2012-05-31"),6), # Text x coordinates
                          y=y_vals)

# - TTC-mean & confidence interval calculations
confLevel <- 0.95
vEventRates_Mean <- c(mean(BasAUC_start$AUC_Val, na.rm=T), mean(AdvAUC_start$AUC_Val, na.rm=T),
                      mean(LRAUC_start$AUC_Val, na.rm=T), mean(STAUC_start$AUC_Val, na.rm=T),
                      mean(MAUC_start$AUC_Val, na.rm=T), mean(MTAUC_start$AUC_Val, na.rm=T))
vEventRates_stErr <- c(sd(BasAUC_start$AUC_Val, na.rm=T) / sqrt(BasAUC_start[, .N]),
                       sd(AdvAUC_start$AUC_Val, na.rm=T) / sqrt(AdvAUC_start[, .N]),
                       sd(LRAUC_start$AUC_Val, na.rm=T) / sqrt(LRAUC_start[, .N]),
                       sd(STAUC_start$AUC_Val, na.rm=T) / sqrt(STAUC_start[, .N]),
                       sd(MAUC_start$AUC_Val, na.rm=T) / sqrt(MAUC_start[, .N]),
                       sd(MTAUC_start$AUC_Val, na.rm=T) / sqrt(MTAUC_start[, .N]))
vMargin <- qnorm(1-(1-confLevel)/2) * vEventRates_stErr
vLabel <- c(paste0("'TTC-mean over '*italic(t)*' for '*italic(A[t])*' : ", sprintf("%.2f",vEventRates_Mean[1]*100),
                   "% ± ", sprintf("%1.3f", vMargin[1]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(B[t])*' : ", sprintf("%.2f",vEventRates_Mean[2]*100),
                   "% ± ", sprintf("%1.3f", vMargin[2]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(C[t])*' : ", sprintf("%.2f",vEventRates_Mean[3]*100),
                   "% ± ", sprintf("%1.3f", vMargin[3]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(D[t])*' : ", sprintf("%.2f",vEventRates_Mean[4]*100),
                   "% ± ", sprintf("%1.3f", vMargin[4]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(E[t])*' : ", sprintf("%.2f",vEventRates_Mean[5]*100),
                   "% ± ", sprintf("%1.3f", vMargin[5]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(F[t])*' : ", sprintf("%.2f",vEventRates_Mean[6]*100),
                   "% ± ", sprintf("%1.3f", vMargin[6]*100),"%'"))
datAnnotate[, Label:=vLabel]

# - Graphing parameters
chosenFont <- "Cambria"; dpi <- 180
vCol <- brewer.pal(8, "Dark2")[c(2,1,3,5,4,8)]
vLabel <- c("A"=bquote(italic(A[t])~": DtH-Basic"), "B"=bquote(italic(B[t])~": DtH-Advanced"),
            "C"=bquote(italic(C[t])~": CS-LR"), "D"=bquote(italic(D[t])~": CI-tree"),
            "E"=bquote(italic(E[t])~": DtH-Multinomial"), "F"=bquote(italic(F[t])~": Multinomial CI-tree"))
vShape <- c(17, 20, 4, 7, 14, 24) 

# - Create graph
(g1_AUC <- ggplot(datPlot, aes(x=Date, y=AUC_Val)) + theme_minimal() + 
    labs(y=bquote("Discriminatory Power: AUC (%) "), x="Default date (mmmccyy)") + 
    theme(text=element_text(family=chosenFont), legend.position="bottom",
          axis.text.x=element_text(angle=90), 
          strip.background=element_rect(fill="snow2", colour="snow2"),
          strip.text=element_text(size=11, colour="gray50"), strip.text.y.right=element_text(angle=90)) + 
    # Main graph
    # geom_ribbon(aes(fill=Dataset, ymin=AUC_LowerCI, ymax=AUC_UpperCI), alpha=0.2,show.legend = FALSE) + 
    geom_line(aes(colour=Dataset, linetype=Dataset), linewidth=0.3) +    
    geom_point(aes(colour=Dataset, shape=Dataset), size=1.8) + 
    geom_hline(yintercept=0.7, linewidth=0.75) +
    geom_text(data=datAnnotate, aes(x=x, y=y, label=Label), family=chosenFont, size=3.5, hjust=0, parse=T) +
    # Facets & scale options
    scale_colour_manual(name="Model", values=vCol, labels=vLabel) + 
    scale_fill_manual(name="Model", values=vCol, labels=vLabel) +
    scale_shape_manual(name=bquote("Model"), values=vShape, labels=vLabel) + 
    scale_linetype_discrete(name=bquote("Model"), labels=vLabel) + 
    scale_x_date(date_breaks=paste0(6, " month"), date_labels = "%b %Y") +
    scale_y_continuous(breaks=pretty_breaks(), label=percent)
)

# - Save graph
ggsave(g1_AUC, file=paste0(genFigPath, "AUC_DefaultCohort_StartTime.png"),
       width=1200/dpi, height=1000/dpi, dpi=dpi, bg="white")


# --- 4 Create AUC over-time graph | Default cohort stop time
# - Create final dataset for ggplot
datPlot <- rbind(BasAUC_stop, LRAUC_stop, AdvAUC_stop,
                 STAUC_stop, MAUC_stop, MTAUC_stop)

# - Annotation parameters
# Location of annotations
start_y <- 0.675; space <- 0.025
y_vals <- c(start_y,start_y-space*1:5)
# Creating an annotation dataset for easier annotations
datAnnotate <- data.table(MeanAUC=NULL, Dataset=c("A","B","C", "D", "E", "F"),
                          x=rep(as.Date("2012-05-31"),6), # Text x coordinates
                          y=y_vals)

# - TTC-mean & confidence interval calculations
confLevel <- 0.95
vEventRates_Mean <- c(mean(BasAUC_stop$AUC_Val, na.rm=T), mean(AdvAUC_stop$AUC_Val, na.rm=T),
                      mean(LRAUC_stop$AUC_Val, na.rm=T), mean(STAUC_stop$AUC_Val, na.rm=T),
                      mean(MAUC_stop$AUC_Val, na.rm=T), mean(MTAUC_stop$AUC_Val, na.rm=T))
vEventRates_stErr <- c(sd(BasAUC_stop$AUC_Val, na.rm=T) / sqrt(BasAUC_stop[, .N]),
                       sd(AdvAUC_stop$AUC_Val, na.rm=T) / sqrt(AdvAUC_stop[, .N]),
                       sd(LRAUC_stop$AUC_Val, na.rm=T) / sqrt(LRAUC_stop[, .N]),
                       sd(STAUC_stop$AUC_Val, na.rm=T) / sqrt(STAUC_stop[, .N]),
                       sd(MAUC_stop$AUC_Val, na.rm=T) / sqrt(MAUC_stop[, .N]),
                       sd(MTAUC_stop$AUC_Val, na.rm=T) / sqrt(MTAUC_stop[, .N]))
vMargin <- qnorm(1-(1-confLevel)/2) * vEventRates_stErr
vLabel <- c(paste0("'TTC-mean over '*italic(t)*' for '*italic(A[t])*' : ", sprintf("%.2f",vEventRates_Mean[1]*100),
                   "% ± ", sprintf("%1.3f", vMargin[1]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(B[t])*' : ", sprintf("%.2f",vEventRates_Mean[2]*100),
                   "% ± ", sprintf("%1.3f", vMargin[3]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(C[t])*' : ", sprintf("%.2f",vEventRates_Mean[3]*100),
                   "% ± ", sprintf("%1.3f", vMargin[2]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(D[t])*' : ", sprintf("%.2f",vEventRates_Mean[4]*100),
                   "% ± ", sprintf("%1.3f", vMargin[2]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(E[t])*' : ", sprintf("%.2f",vEventRates_Mean[5]*100),
                   "% ± ", sprintf("%1.3f", vMargin[2]*100),"%'"),
            paste0("'TTC-mean over '*italic(t)*' for '*italic(F[t])*' : ", sprintf("%.2f",vEventRates_Mean[6]*100),
                   "% ± ", sprintf("%1.3f", vMargin[2]*100),"%'"))
datAnnotate[, Label:=vLabel]

# - Graphing parameters
chosenFont <- "Cambria"; dpi <- 180
vCol <- brewer.pal(8, "Dark2")[c(2, 1, 3, 5, 4, 8)]
vLabel <- c("A"=bquote(italic(A[t])~": DtH-Basic"), "B"=bquote(italic(B[t])~": DtH-Advanced"),
            "C"=bquote(italic(C[t])~": CS-LR"), "D"=bquote(italic(D[t])~": ST"),
            "E"=bquote(italic(E[t])~": DtH-Mulinomial"), "F"=bquote(italic(F[t])~": Multinomial CI-tree"))
vShape <- c(17, 20, 4, 7, 14, 24) 

# - Create graph
(g2_AUC <- ggplot(datPlot, aes(x=Date, y=AUC_Val)) + theme_minimal() + 
    labs(y=bquote("Discriminatory Power: AUC (%) "), x="Resolution date (mmmccyy)") + 
    theme(text=element_text(family=chosenFont), legend.position="bottom",
          axis.text.x=element_text(angle=90), 
          strip.background=element_rect(fill="snow2", colour="snow2"),
          strip.text=element_text(size=11, colour="gray50"), strip.text.y.right=element_text(angle=90)) + 
    # Main graph
    # geom_ribbon(aes(fill=Dataset, ymin=AUC_LowerCI, ymax=AUC_UpperCI), alpha=0.2,show.legend = FALSE) + 
    geom_line(aes(colour=Dataset, linetype=Dataset), linewidth=0.3) +    
    geom_point(aes(colour=Dataset, shape=Dataset), size=1.8) + 
    geom_hline(yintercept=0.7, linewidth=0.75) +
    geom_text(data=datAnnotate, aes(x=x, y=y, label=Label), family=chosenFont, size=3.5, hjust=0, parse=TRUE) +
    # Facets & scale options
    scale_colour_manual(name="Model", values=vCol, labels=vLabel) + 
    scale_fill_manual(name="Model", values=vCol, labels=vLabel) +
    scale_shape_manual(name=bquote("Model"), values=vShape, labels=vLabel) + 
    scale_linetype_discrete(name=bquote("Model"), labels=vLabel) + 
    scale_x_date(date_breaks=paste0(6, " month"), date_labels = "%b %Y") +
    scale_y_continuous(breaks=pretty_breaks(), label=percent)
)

# - Save graph
ggsave(g2_AUC, file=paste0(genFigPath, "AUC_DefaultCohort_StopTime.png"), width=1200/dpi, height=1000/dpi, dpi=dpi, bg="white")
