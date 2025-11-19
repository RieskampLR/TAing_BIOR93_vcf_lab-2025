
args = commandArgs(trailingOnly=TRUE)

if (length(args)< 1) {
  stop("One argument must be supplied: output from vcftools --FST", call.=FALSE)
}

df1 <- read.delim(args[1], header = T)
df1 <- df1[order(df1[,1], df1[,2]),]

prefix <- gsub(".weir.fst", "", args[1])

df1_y <- grep( "FST", names(df1))


for(i in 1:length(df1_y)){
  if(df1_y[i] < 5){
    plot_title <- "SNPwise Weir and Cockerham's Fst"
    x_lab <- "SNP position (continuous)"
  } else {
    plot_title <- "Windowed Weir and Cockerham's Fst"
    x_lab <- "Window Start (continuous)"
  }

df2 <- df1[,c(1, 2, df1_y[i])]
chr_len <- 0
df_cont <- data.frame()
manhattan_cols <- rep(c("steelblue", "coral"), length.out =length(unique(df2[,1])))
for (k in 1:length(unique(df2[,1]))){
  chr <- unique(df2[,1])[k]
  df_sub <- df2[df2[,1] == chr,]
  df_sub$pos_cont <- df_sub[,2] + chr_len
  df_sub$col <- manhattan_cols[k]
  chr_len <- max(df_sub$pos_cont) 
  df_cont <- rbind(df_cont, df_sub)
}

pdf(paste(prefix, names(df1)[df1_y[i]],"manhattan.pdf", sep = "."), height = 4, width = 10)

plot(df_cont$pos_cont, df_cont[,3], 
     # col = df[,1],
     ylim = c(0,1), 
     main = plot_title, 
     xlab=x_lab, 
     ylab=names(df1)[df1_y[i]],
     pch = 20, cex = 0.5,
     col = df_cont$col) 
dev.off()
}