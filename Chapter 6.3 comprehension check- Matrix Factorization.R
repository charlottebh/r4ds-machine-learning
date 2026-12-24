#Chapter 6.3 comprehension check - Matrix Factorization
# Singular value decomposition (SVD)

#we will construct a dataset that represents grade scores for 100 
#students in 24 different subjects. The overall average has been 
#removed so this data represents the percentage point each student 
#received above or below the average test score. 
set.seed(1987, sample.kind = "Rounding")

n <- 100
k <- 8 #number of tests per subject
#This builds the 3×3 covariance matrix for the three subjects:
Sigma <- 64  * matrix(
  c(1, .75, .5, .75, 1, .5, .5, .5, 1), 
  3, 3
  ) 
#Each subject has variance 64 (standard deviation 8). 
#Math and Science have a correlation of 0.75, while Arts has 
#a correlation of 0.5 with each of them. 
#This Sigma is not the Σ of singular values in SVD.
#	      Math	Science	Arts
#Math	    64	48	32
#Science	48	64	32
#Arts	    32	32	64

?MASS::mvrnorm()
m <- MASS::mvrnorm(n, rep(0, 3), Sigma)
#This draws 100 samples from a multivariate normal distribution
#with mean 0 for all three subjects. The result m is a 100*3 matrix
#of each student's underlying ability. 

m <- m[order(rowMeans(m), decreasing = TRUE),]
y <- m %x% matrix(rep(1, k), nrow = 1) + matrix(rnorm(matrix(n*k*3)), n, k*3)
#%x% is the Kronecker product. Here it repeats each column of m 8 times, turning 100×3 into 100×24.
#So score = underlying ability + random test-day noise.

colnames(y) <- c(paste(rep("Math",k), 1:k, sep="_"),
                 paste(rep("Science",k), 1:k, sep="_"),
                 paste(rep("Arts",k), 1:k, sep="_"))
?matrix

#Q1 visualize the test scores
my_image <- function(x, zlim = range(x), ...){
  colors = rev(RColorBrewer::brewer.pal(9, "RdBu"))
  cols <- 1:ncol(x)
  rows <- 1:nrow(x)
  image(cols, rows, t(x[rev(rows),,drop=FALSE]), xaxt = "n", yaxt = "n",
        xlab="", ylab="",  col = colors, zlim = zlim, ...)
  abline(h=rows + 0.5, v = cols + 0.5)
  axis(side = 1, cols, colnames(x), las = 2)
}
my_image(y)


#Q2 examine the correlation between the test scores directly:
my_image(cor(y), zlim = c(-1,1))
range(cor(y))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las = 2)




#Q3
s <- svd(y)
names(s)

y_svd <- s$u %*% diag(s$d) %*% t(s$v)
max(abs(y - y_svd))

str(s$v)
str(s$u)
str(s$d)

s <- svd(y)
z <- y %*% s$v         # rotate: equals UD
a <- s$u %*% s$d
y2 <- z %*% t(s$v)     # rotate back: equals y
all.equal(y, y2, check.attributes = FALSE)   # TRUE


#compute the sum of squares of columns of Y
ss_y <- colSums(y^2)
ss_yv <- colSums(y_svd^2)
sum(ss_y) 
sum(ss_yv)

#recommended code for Q3:
ss_y <- apply(y^2, 2, sum)
ss_yv <- apply((y%*%s$v)^2, 2, sum)
sum(ss_y)
sum(ss_yv)


#Q4
plot(ss_y)
plot(ss_yv)
#SVD should reveal this redundancy, with three singular values much larger than the rest. You can check:
plot(s$d) #singular values
sum(s$d[1:3]^2)/sum(s$d^2) #share captured by the first three = 0.989

#Q5
plot(sqrt(ss_yv))
plot(s$d)
plot(sqrt(ss_yv), s$d)
#recommended code:
data.frame(x = sqrt(ss_yv), y = s$d) %>%
  ggplot(aes(x,y)) +
  geom_point()

#Q6 compute the percent of total variability
# that is explained by the first three columns of YV
#SVD should reveal this redundancy, with three singular values much larger than the rest. You can check:
plot(s$d) #singular values
sum(s$d[1:3]^2)/sum(s$d^2) #share captured by the first three = 0.989

#Q7 use the sweep function to compute UD without constructing
# diag(s$d) or using matrix multiplication
identical(s$u %*% diag(s$d), 
          sweep(s$u, 2, s$d, FUN="*"))

#Q8 compute the average score of each student,
# plot it against U1d1,1
r_avg <- rowMeans(y)
u1d1 <- s$u[, 1]
plot(r_avg, u1d1)
#corrected code:
plot(s$u[, 1]*s$d[1], rowMeans(y))
str(s$v)

#Q9 make an image plot of V 
my_image(s$v)


#Q10 
s$u[, 1]
plot(s$u[, 1],ylim = c(-0.25, 0.25))
plot(s$v[, 1],ylim = c(-0.25, 0.25))
s$d[1]
dat <- s$d[1]*s$u[, 1]%*% t(s$v[, 1])
colnames(dat) <- colnames(y)    # restore the test labels

dim(dat)          # 100 24
my_image(dat, zlim = range(y))
my_image(y)

#recommended code: 
plot(s$u[, 1], ylim = c(-0.25,0.25))
plot(s$v[, 1], ylim = c(-0.25, 0.25))
with(s, my_image(
  (u[, 1, drop = FALSE]*d[1]) %*% 
    t(v[, 1, drop= FALSE])
))

#Q11
#explain higher similarity we observed within 
#objects by computing the diff btw our 
#approximation and original data and then
#computing the correlations.
resid <- y - with(s,(u[
  , 1, drop = FALSE
    ]*d[1]) %*% 
      t(v[, 1, drop=FALSE])
  )
my_image(cor(resid), zlim=c(-1,1))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las=2)


#Q11 - explore the second column of SVD
# to explain the within subject correlation
# and the fact that math and science are closer
# to each other than to arts.
plot(s$u[, 2], ylim = c(-0.5,0.5))
plot(s$v[, 2], ylim = c(-0.5, 0.5))
with(s, my_image(
  (u[, 2, drop = FALSE]*d[2]) %*% 
    t(v[, 2, drop= FALSE])
))
my_image(resid)

#Q12 - compute new residuals
resid <- y - with(s, sweep(u[, 1:2], 2, d[1:2], FUN="*")%*%
  t(v[, 1:2]))

my_image(cor(resid), zlim=c(-1,1))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las=2)
plot(s$u[, 3], ylim = c(-0.5,0.5))
plot(s$v[, 3], ylim = c(-0.5, 0.5))
with(s, my_image(
  (u[, 3, drop = FALSE]*d[3]) %*% 
    t(v[, 3, drop= FALSE])
))
my_image(resid)


sum(s$d[1:3]^2)/sum(s$d^2) * 100 # = 0.989

resid <- y - with(s,sweep(u[, 1:3], 2, d[1:3], FUN="*") %*% t(v[, 1:3]))
my_image(cor(resid), zlim = c(-1,1))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las = 2)
#the remaining residuals are independent from each other

final_mod <- with(s, sweep(u[, 1:3], 2, d[1:3], FUN="*") %*% t(v[, 1:3]))
my_image(y, zlim=range(y))
my_image(final_mod, zlim=range(y))
my_image(y-final_mod, zlim=range(y))



