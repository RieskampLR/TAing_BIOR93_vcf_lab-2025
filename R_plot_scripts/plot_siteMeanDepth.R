
args = commandArgs(trailingOnly=TRUE)

if (length(args)< 1) {
  stop("At least one argument must be supplied: output from vcftools --site-mean-depth", call.=FALSE)
}

df1 <- read.delim(args[1], header = T)

pdf("read_depth_unfiltered.pdf", height = 4, width = 5)
hist(df1$MEAN_DEPTH, main="Read depth histogram",
     xlab="Mean read depth",
     ylab="Frequency",
     sub="All data, including read depth outliers")
dev.off()
lc <- quantile(df1$MEAN_DEPTH, 0.025)[[1]]
uc <- quantile(df1$MEAN_DEPTH, 0.975)[[1]]
df2 <- df1[df1$MEAN_DEPTH > lc & df1$MEAN_DEPTH < uc,]

pdf("read_depth_filtered.pdf", height = 4, width = 5)
hist(df2$MEAN_DEPTH, main="Read depth histogram",
     xlab="Mean read depth",
     ylab="Frequency",
     sub="Filtered to exclude outlier sites (<2.5% or >97.5% coverge)")
dev.off()
