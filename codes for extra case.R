```{r remove cols and rows with >30% NA_function}
NA_remove30 <- function(df){
  threshold <- 0.3 #for a 20% cut-off
  
  #rows
  n <- length(df)
  keep <- rowMeans(is.na(df[ , 1:n])) <= 0.7
  df <- df[keep, ] %>% 
    dplyr::select(where(~mean(is.na(.)) <= threshold)) #cols
  
  return(df)
}
```


```{r remove cols(NA>30%) of df}
# df_rm_na <- NA_remove30(df1_factor_na)
# dim(df_rm_na)
# 
# #na profile plot
# na_plot_rmna_dir <- file.path(plot_dir,
#                               "na_plot_rmna30.pdf")
# 
# na_plot_rmna <- NA_barplot(df_rm_na)
# na_plot_rmna1 <- na_plot_rmna + theme(axis.text.y = element_text(size=3))
# na_plot_rmna1
# ggsave(na_plot_rmna_dir, na_plot_rmna1, width = 10, height = 5)

# df_fi <- df_rm_na

```




```{r function_plot_relative_frequencies, echo=echo_f, eval=eval_f}
plot_relative_frequencies <- function(df=df_freq,
                                      variable) {
  
  
  var_sym <- rlang::ensym(variable)
  
  # Calculate percentages
  df_percent <- df %>%
    filter({{ variable }} != "Unknown") %>% 
    group_by(   Anxiety_severity, {{ variable }}) %>%
    summarise(count = n()) %>%
    mutate(percentage = count / sum(count) * 100,
           cumsum = cumsum(percentage), 
           label= paste0( Anxiety_severity, "\n", " (N=", sum(count), ")"))
  
  xlabs <- unique(df_percent$label)
  
  nam <- colnames(df)
  # Create a bar plot
  p <- ggplot(df_percent, 
              aes(x = Anxiety_severity,
                  y = percentage,
                  fill = {{ variable }})) +
    geom_bar(stat = "identity",
             color = "black",  
             position = "dodge") +
    
    scale_x_discrete(labels=xlabs)+
    scale_fill_manual(values = c("Yes" = "#ea5a49",
                                 "No" = "#9ecae1",
                                 "Unknown" = "#fff7bc")) +
    
    ylab(paste0("Percentage for frequencies of ", as.character(variable))) +
    #str_replace_all(nam[ which(nam %in% names(df[,variable])) ], "_", " "))) +
    
    #ylab("Proportion of frequencies")+
    
    #print(IrisPlot + ggtitle("Title"))
    
    my_theme+ 
    scale_y_continuous(expand = expansion(mult = c(0,0)),
                       limits = c(0,102))+
    theme(axis.title = element_text(size = 11,  face = "bold")) 
  
  
  chis_test <-  df %>% 
    summarise(chi_square_p_value = chisq.test(
      table(Anxiety_severity, !!var_sym))$p.value)
  
  p1 <- p + annotate("text", 
                     x = 1.5, y = 99,
                     # hjust = 1, vjust = 0, 
                     label = paste("p.value=", 
                                   signif(chis_test$chi_square_p_value, 4)),
                     fontface = "bold") #Chi-square
  
  print(p1)
  
}

```






```{r}
# Use lapply to generate plots for each variable
plots_list <- lapply(variables_freq, function(variable) {
  plot_relative_frequencies(df_freq, !!as.name(variable))
  #plot_relative_frequencies(df_cardi, variable)
})



plots_list

```




```{r}

# # Display the plots (optional)
# for (i in seq_along(variables_to_plot)) {
#   print(plots_list[[i]])
# }


for (n in 1:length(plots_list)) {
  freq_cols <- names(df_cardi)[1:22] 
  freq_dir <- file.path(plot_dir, "freq_plot/")
  #  pdf(file=pca_plot, useDingbats = FALSE)
  pdf(file=paste0(freq_dir,
                  freq_cols[n],
                  ".pdf", sep=""),
      useDingbats = FALSE,
      width = 7, height = 6)
  # tiff(file=
  #        paste0(cyto_vp, "/cyto_blood/", cols[n], ".tiff" , sep=""),
  #      units="in", width=5, height=5, res=300)
  print(plots_list[n])   # 这里一定要print()出来。或者直接plot()出来，否则pdf是空的
  dev.off()
}
```