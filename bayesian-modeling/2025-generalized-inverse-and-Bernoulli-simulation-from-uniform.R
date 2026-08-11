# Let us impxlement the genearlization of the inverse cdf transform 
# for simulating a Bernoulli random variable with success probability p 

p <- 0.25

gen_inv_cdf <- function(u){
  (u>=(1-p))*1
}

gen_inv_cdf(u=0.3)
gen_inv_cdf(u=0.8)
gen_inv_cdf(u=0.75)

unif_sim <- runif(100000)
bern_sim <- gen_inv_cdf(unif_sim)

prop.table(table(bern_sim))

prop.table(table(unif_sim >= 1- p))

hist(unif_sim)
hist(1-unif_sim)

prop.table(table(1-unif_sim >= 1- p))
prop.table(table(-unif_sim >= - p))
prop.table(table(unif_sim <=  p))




