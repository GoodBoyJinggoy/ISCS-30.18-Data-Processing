crla_cleaned <- read.csv("crla_cleaned.csv", header = TRUE)
crla_i <- read.csv("crla_i.csv", header = TRUE)
crla_iii <- read.csv("crla_iii.csv", header = TRUE)
crla_viii <- read.csv("crla_viii.csv", header = TRUE)
crla_ix <- read.csv("crla_ix.csv", header = TRUE)
crla_car <- read.csv("crla_car.csv", header = TRUE)

ellna_cleaned <- read.csv("ellna_cleaned.csv", header = TRUE)
ellna_i <- read.csv("ellna_i.csv", header = TRUE)
ellna_iii <- read.csv("ellna_iii.csv", header = TRUE)
ellna_viii <- read.csv("ellna_viii.csv", header = TRUE)
ellna_ix <- read.csv("ellna_ix.csv", header = TRUE)
ellna_car <- read.csv("ellna_car.csv", header = TRUE)

nat_cleaned <- read.csv("nat_cleaned.csv", header = TRUE)

# CRLA Analysis
# Due to a lack of data outside of the 25-26 assessment, we will instead test 
# the hypothesis that half of the test takers are at the 
# transitioning level or at grade level, vs. the alternative hypothesis
# that less than half of the students are at this level.
# Formula taken from Chapter 6.3 of An Introduction to Mathematical
# Statistics and its Applications, 5th edition.

# alpha = 0.05
# H0: p = 0.5
# H1: p < 0.5 (one-tailed)
# acceptance region: -1.64 < z
crla_categories <- c("Low Emerging", "High Emerging", "Developing", "Transitioning", "At Grade Level")

crla_tot_sum <- c(sum(crla_cleaned$school_low_emerging_total), sum(crla_cleaned$school_high_emerging_total), sum(crla_cleaned$school_developing_total),sum(crla_cleaned$school_transitioning_total),sum(crla_cleaned$school_at_grade_level_total))
crla_tot_plot <- barplot(height = crla_tot_sum, names.arg = crla_categories, cex.names = 0.5)
n <- sum(crla_cleaned$n_test_takers)
k <- sum(crla_cleaned$school_transitioning_total) + sum(crla_cleaned$school_at_grade_level_total)
z <- (k-(n*.5))/sqrt(n*0.5*0.5) # reject H0

crla_i_sum <- c(sum(crla_i$school_low_emerging_total), sum(crla_i$school_high_emerging_total), sum(crla_i$school_developing_total),sum(crla_i$school_transitioning_total),sum(crla_i$school_at_grade_level_total))
crla_i_plot <- barplot(height = crla_i_sum, names.arg = crla_categories, cex.names = 0.5)
n <- sum(crla_i$n_test_takers)
k <- sum(crla_i$school_transitioning_total) + sum(crla_i$school_at_grade_level_total)
z <- (k-(n*.5))/sqrt(n*0.5*0.5) # reject H0

crla_iii_sum <- c(sum(crla_iii$school_low_emerging_total), sum(crla_iii$school_high_emerging_total), sum(crla_iii$school_developing_total),sum(crla_iii$school_transitioning_total),sum(crla_iii$school_at_grade_level_total))
crla_iii_plot <- barplot(height = crla_iii_sum, names.arg = crla_categories, cex.names = 0.5)
n <- sum(crla_iii$n_test_takers)
k <- sum(crla_iii$school_transitioning_total) + sum(crla_iii$school_at_grade_level_total)
z <- (k-(n*.5))/sqrt(n*0.5*0.5) # reject H0

crla_viii_sum <- c(sum(crla_viii$school_low_emerging_total), sum(crla_viii$school_high_emerging_total), sum(crla_viii$school_developing_total),sum(crla_viii$school_transitioning_total),sum(crla_viii$school_at_grade_level_total))
crla_viii_plot <- barplot(height = crla_viii_sum, names.arg = crla_categories, cex.names = 0.5)
n <- sum(crla_viii$n_test_takers)
k <- sum(crla_viii$school_transitioning_total) + sum(crla_viii$school_at_grade_level_total)
z <- (k-(n*.5))/sqrt(n*0.5*0.5) # reject H0

crla_ix_sum <- c(sum(crla_ix$school_low_emerging_total), sum(crla_ix$school_high_emerging_total), sum(crla_ix$school_developing_total),sum(crla_ix$school_transitioning_total),sum(crla_ix$school_at_grade_level_total))
crla_ix_plot <- barplot(height = crla_ix_sum, names.arg = crla_categories, cex.names = 0.5)
n <- sum(crla_ix$n_test_takers)
k <- sum(crla_ix$school_transitioning_total) + sum(crla_ix$school_at_grade_level_total)
z <- (k-(n*.5))/sqrt(n*0.5*0.5) # reject H0

crla_car_sum <- c(sum(crla_car$school_low_emerging_total), sum(crla_car$school_high_emerging_total), sum(crla_car$school_developing_total),sum(crla_car$school_transitioning_total),sum(crla_car$school_at_grade_level_total))
crla_car_plot <- barplot(height = crla_car_sum, names.arg = crla_categories, cex.names = 0.5)
n <- sum(crla_car$n_test_takers)
k <- sum(crla_car$school_transitioning_total) + sum(crla_car$school_at_grade_level_total)
z <- (k-(n*.5))/sqrt(n*0.5*0.5) # do not reject H0

# ELLNA Analysis
# We investigate the scores per region across the average of English, Filipino, and Mother Tongue scores.
# We test the null hypothesis that most students scored at least 65% versus
# the alternative hypothesis that most students scored less than 65%.

# alpha = 0.05
# H0: p = 0.5
# H1: p < 0.5 (one-tailed)
# acceptance region: -1.64 < z

mean(ellna_cleaned$english_mps)
mean(ellna_cleaned$filipino_mps)
mean(ellna_cleaned$mother_tongue_mps)

ellna_cleaned_ms <- (ellna_cleaned$english_mps/3) + (ellna_cleaned$filipino_mps/3) + (ellna_cleaned$mother_tongue_mps/3)
hist(ellna_cleaned_ms)
n <- sum(ellna_cleaned$n_test_takers)
above_65 <- 0
for(i in 1:nrow(ellna_cleaned)){
 if (ellna_cleaned_ms[i] > 65){
  above_65 <- above_65 + ellna_cleaned[i,2]
 }
}
k <- above_65
z <- (k-(n*.5))/sqrt(n*0.5*0.5) #do not reject H0

ellna_i_ms <- (ellna_i$english_mps/3) + (ellna_i$filipino_mps/3) + (ellna_i$mother_tongue_mps/3)
hist(ellna_i_ms)
n <- sum(ellna_i$n_test_takers)
above_65 <- 0
for(i in 1:nrow(ellna_i)){
 if (ellna_i_ms[i] > 65){
  above_65 <- above_65 + ellna_i[i,2]
 }
}
k <- above_65
z <- (k-(n*.5))/sqrt(n*0.5*0.5) #reject H0

ellna_iii_ms <- (ellna_iii$english_mps/3) + (ellna_iii$filipino_mps/3) + (ellna_iii$mother_tongue_mps/3)
hist(ellna_iii_ms)
n <- sum(ellna_iii$n_test_takers)
above_65 <- 0
for(i in 1:nrow(ellna_iii)){
 if (ellna_iii_ms[i] > 65){
  above_65 <- above_65 + ellna_iii[i,2]
 }
}
k <- above_65
z <- (k-(n*.5))/sqrt(n*0.5*0.5) #reject H0

ellna_viii_ms <- (ellna_viii$english_mps/3) + (ellna_viii$filipino_mps/3) + (ellna_viii$mother_tongue_mps/3)
hist(ellna_viii_ms)
n <- sum(ellna_viii$n_test_takers)
above_65 <- 0
for(i in 1:nrow(ellna_viii)){
 if (ellna_viii_ms[i] > 65){
  above_65 <- above_65 + ellna_viii[i,2]
 }
}
k <- above_65
z <- (k-(n*.5))/sqrt(n*0.5*0.5) #do not reject H0

ellna_ix_ms <- (ellna_ix$english_mps/3) + (ellna_ix$filipino_mps/3) + (ellna_ix$mother_tongue_mps/3)
hist(ellna_ix_ms)
n <- sum(ellna_ix$n_test_takers)
above_65 <- 0
for(i in 1:nrow(ellna_ix)){
 if (ellna_ix_ms[i] > 65){
  above_65 <- above_65 + ellna_ix[i,2]
 }
}
k <- above_65
z <- (k-(n*.5))/sqrt(n*0.5*0.5) #reject H0

ellna_car_ms <- (ellna_car$english_mps/3) + (ellna_car$filipino_mps/3) + (ellna_car$mother_tongue_mps/3)
hist(ellna_car_ms)
n <- sum(ellna_car$n_test_takers)
above_65 <- 0
for(i in 1:nrow(ellna_car)){
 if (ellna_car_ms[i] > 65){
  above_65 <- above_65 + ellna_car[i,2]
 }
}
k <- above_65
z <- (k-(n*.5))/sqrt(n*0.5*0.5) #reject H0

# NAT Analysis
# We investigate the scores across the average of English and Filipino.
# We test the null hypothesis that most students scored at least 65% versus
# the alternative hypothesis that most students scored less than 65%.
# Note: Analysis per region has been omitted.

# alpha = 0.05
# H0: p = 0.5
# H1: p < 0.5 (one-tailed)
# acceptance region: -1.64 < z

mean(nat_cleaned$english_mps)
mean(nat_cleaned$filipino_mps)

nat_ms = (nat_cleaned$english_mps/2) + (nat_cleaned$filipino_mps/2)
hist(nat_ms)
n <- sum(nat_cleaned$n_test_takers)
above_65 <- 0
for(i in 1:nrow(nat_cleaned)){
 if (nat_ms[i] > 65){
  above_65 <- above_65 + nat_cleaned[i,2]
 }
}
k <- above_65
z <- (k-(n*.5))/sqrt(n*0.5*0.5) #do not reject H0
