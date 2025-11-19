args = commandArgs(trailingOnly=TRUE)

if (length(args)< 1) {
  stop("One arguments must be supplied: .Q output from admixture analysis. You may also supply a list of sample names ", call.=FALSE)
}

df1 <- read.table(args[1], header = F)
prefix <- gsub(".Q", "", args[1])
k = ncol(df1)

if(length(args)==2){
  samplenames = read.table(args[2], header = F)[,1]
  names_las = 2
} else {
  samplenames = seq(1:dim(df1)[1])
  names_angle = 0
  names_las = 1
}

pdf(paste(prefix, "admixture.Barplot.pdf", sep = "."), height = 4, width = 8)
t_df1 <- t(as.matrix(df1))
colnames(t_df1) <- samplenames
barplot(t_df1, col=rainbow(k),
        xlab="Individual", 
        ylab="Ancestry", 
        border=NA,
        las=names_las)
dev.off()
