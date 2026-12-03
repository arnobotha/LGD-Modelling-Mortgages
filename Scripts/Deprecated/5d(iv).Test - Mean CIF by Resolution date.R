### Assume script 5d has been interactively run up to before all graphs


# ============ 11. Mean CIFs at spell-end over resolution cohort ============

# --- 1 Create data for plotting
# -- 1.1 Plotting data
# - Set plotting data date window
date_xlim <- c(min(datCredit$Date) %m+% months(6), max(datCredit$Date) %m-% months(12))

# - Aggregate data at resolution date, having imposed a maximum spell age in aligning with
# the write-off term-structure diagnostic
datPlot <- datCredit[TimeInDefSpell==DefSpell_Age & DefSpell_Age <= 84,
                     .(Empirical_KM=mean(CIF_KM, na.rm=T),
                       Basic_DtH=mean(CIF_bas, na.rm=T),
                       Advanced_DtH=mean(CIF_adv, na.rm=T),
                       SurvTree=mean(CIF_survtree, na.rm=T),
                       Mult=mean(CIF_mult, na.rm=T),
                       MultSurvTree=mean(CIF_mult_survtree, na.rm=T)),
                     by=.(Date)]

# - Pivot data to facilitate graphing
datPlot <- datPlot[Date>=date_xlim[1] & Date<=date_xlim[2]] %>%
  pivot_longer(cols=c("Empirical_KM", "Basic_DtH", "Advanced_DtH", "SurvTree"),
               values_to="WOff_Rate", names_to="Model") %>% data.table() %>% setorder(Date)


# -- 1.2 Annotation data
# - Location of annotations
start_y <- 0.35; space <- 0.035
y_vals <- c(start_y,start_y-space*1:2)

# - Creating an annotation dataset for easier annotations
datAnno <- data.table(MeanAUC=NULL, Dataset=c("A-B","A-C", "A-D"),
                      x=as.Date("2015-01-31"), # Text x coordinates
                      y=y_vals)

# - Estimate MAEs
vEventRates_MAE <- c(mean(abs(datPlot[Model=="Empirical_KM", WOff_Rate]-datPlot[Model=="Basic_DtH", WOff_Rate]), na.rm=T),
                     mean(abs(datPlot[Model=="Empirical_KM", WOff_Rate]-datPlot[Model=="Advanced_DtH", WOff_Rate]), na.rm=T),
                     mean(abs(datPlot[Model=="Empirical_KM", WOff_Rate]-datPlot[Model=="SurvTree", WOff_Rate]), na.rm=T))

# - Create and assign labels
series_labels_mae <- c("B[t]", "C[t]", "D[t]")
vLabel_MAE <- sapply(seq_along(series_labels_mae), function(i) {
  paste0("'MAE between '*italic(", series_labels_mae[i], ")*' and '*italic(A[t])*' : ",
         sprintf('%.2f', vEventRates_MAE[i] * 100), "%'")
})
datAnno[, Label:=vLabel_MAE]


# --- 2 Create plot
# - Refactor levels
datPlot[,Model:=case_when(Model=="Empirical_KM"~"a_Empirical", Model=="Basic_DtH"~"b_Basic_DtH",
                          Model=="Advanced_DtH"~"c_Advanced_DtH", Model=="SurvTree"~"d_SurvTree")]

# - Graphing parameters
chosenFont <- "Cambria"; dpi <- 180
vCol <- brewer.pal(8, "Dark2")[c(2, 1, 3, 5, 7, 4)]
vLabel <- c("a_Empirical"=bquote(italic(A[t])~": Empirical"), "b_Basic_DtH"=bquote(italic(B[t])~": DtH-Basic"),
            "c_Advanced_DtH"=bquote(italic(C[t])~": DtH-Advanced"), "d_SurvTree"=bquote(italic(D[t])~": CI-tree"))
vShape <- c(17, 20, 4, 7, 12, 14)
date_forecast_start <- max(datCredit[Sample=="Train",Date])

# - Plot
(g2_ResolRate <- ggplot(data=datPlot, aes(x=Date, y=WOff_Rate)) + theme_minimal() +
    labs(y=bquote("Mean Cumulative Incidence Function (CIF)"), x=bquote("Resolution date (mmmccyy)")) + 
    theme(text=element_text(family=chosenFont), legend.position="bottom",
          axis.text.x=element_text(angle=90), 
          strip.background=element_rect(fill="snow2", colour="snow2"),
          strip.text=element_text(size=11, colour="gray50"), strip.text.y.right=element_text(angle=90)) + 
    # Main graph
    geom_line(aes(colour=Model, linetype=Model)) +
    geom_point(aes(colour=Model, shape=Model)) +
    # Annotations
    geom_text(data=datAnno, aes(x=x, y=y, label=Label), parse=T, family=chosenFont) +
    # Forecasting period
    geom_vline(aes(xintercept=max(datCredit[Sample=="Train",Date])), linetype="dashed", colour="black") +
    annotate(geom="text", x=date_forecast_start, y=Inf, label="Forecast start", angle=90, vjust=-0.5, hjust=1,
             size=3, alpha=0.5, family=chosenFont) +
    # Facets & scale options
    scale_colour_manual(name="Model", values=vCol, labels=vLabel, guide=guide_legend(nrow=2, byrow=T)) +
    scale_fill_manual(name="Model", values=vCol, labels=vLabel, guide=guide_legend(nrow=2, byrow=T)) +
    scale_shape_manual(name="Model", values=vShape, labels=vLabel, guide=guide_legend(nrow=2, byrow=T)) +
    scale_linetype_discrete(name="Model", labels=vLabel, guide=guide_legend(nrow=2, byrow=T)) +
    scale_x_date(date_breaks="12 month", date_labels="%b %Y") +
    scale_y_continuous(breaks=pretty_breaks(), labels=percent))

### CONCLUSION: Seems to give implausible results: the DtH-Advanced model is again the worst-performing.
# Moreover, the empirical line does not seemingly react to known macroeconomic events.

# - Save graph
dpi <-180
ggsave(g2_ResolRate, file=paste0(genFigPath, "WriteOff_ResolRate_MeanCIF.png"),
       width=1600/dpi, height=1000/dpi, dpi=dpi, bg="white")