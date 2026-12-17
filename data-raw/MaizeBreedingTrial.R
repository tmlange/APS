# Regenerate the MaizeBreedingTrial data sets.
#
# Run from anywhere inside the package: Rscript data-raw/MaizeBreedingTrial.R
# Requires: usethis.
# Seeds are set throughout, but exact .rda bytes depend on R and RNG versions.
# See data-raw/README.md for details.

# Code to prepare the `MaizeBreedingTrial` data sets phenotype and genotype

# Simulate yield ####

## Create causal SNPs ####
# Create 20 SNPs that will be causing differences in the yield
# These 20 SNPs will not be associated with each other

set.seed(123)

n <- 250
n_causal <- 20
maf_causal_yield <- runif(n_causal, 0.05, 0.5)

G_causal_yield <- matrix(
  rbinom(n * n_causal, 2, prob = rep(maf_causal_yield, each = n)),
  nrow = n,
  ncol = n_causal
)

# Rename causal SNPs
colnames(G_causal_yield) <- paste0(
  "SNP_YLD_",
  sprintf("%02d", 1:ncol(G_causal_yield))
)


## Simulate yield data ####

set.seed(123)
yield <- rnorm(n, 90, 2)

# simulate marker effects
SNP_effects <- seq(10, 1, length.out = ncol(G_causal_yield)/2)

for(j in 1:(ncol(G_causal_yield)/2)){
  
  causal_snp <- G_causal_yield[,j]
  
  for(i in 1:n) {
    
    # if the major allele occurs homozygous, reduce the yield
    if (causal_snp[i] == 0) {
      yield[i] <- yield[i] + rnorm(1, -SNP_effects[j], 0.5)
    }
    
    # if the minor allele occurs homozygous, increase the yield
    if (causal_snp[i] == 2) {
      yield[i] <- yield[i] + rnorm(1, SNP_effects[j], 0.5)
    }
  }
}

for(j in (ncol(G_causal_yield)/2+1):ncol(G_causal_yield)){
  
  causal_snp <- G_causal_yield[,j]
  
  for(i in 1:n) {
    
    # if the major allele occurs homozygous, increase the yield
    if (causal_snp[i] == 0) {
      yield[i] <- yield[i] + rnorm(1, SNP_effects[(ncol(G_causal_yield)+1)-j], 0.5)
    }
    
    # if the minor allele occurs homozygous, reduce the yield
    if (causal_snp[i] == 2) {
      yield[i] <- yield[i] + rnorm(1, -SNP_effects[(ncol(G_causal_yield)+1)-j], 0.5)
    }
  }
}





# Simulate leaf blight scoring ####

## Create causal SNPs ####
# Let us create 12 SNPs that will be causing differences in the leaf blight scoring
# These 12 SNPs will not be associated with each other

set.seed(123)

n_causal <- 12
maf_causal_leafblight <- runif(n_causal, 0.05, 0.5)

G_causal_leafblight <- matrix(
  rbinom(n * n_causal, 2, prob = rep(maf_causal_leafblight, each = n)),
  nrow = n,
  ncol = n_causal
)

# Rename causal SNPs
colnames(G_causal_leafblight) <- paste0(
  "SNP_LBS_",
  sprintf("%02d", 1:ncol(G_causal_leafblight))
)

## Simulate leaf blight data ####

set.seed(123)
leafblight <- rnorm(n, 5.75, 0.5)


# simulate marker effects
SNP_effects <- seq(2.25, 1.5, length.out = ncol(G_causal_leafblight)/2)

for(j in 1:(ncol(G_causal_leafblight)/2)){
  
  causal_snp <- G_causal_leafblight[,j]
  
  for(i in 1:n) {
    
    # if the major allele occurs homozygous, reduce the leafblight
    if (causal_snp[i] == 0) {
      leafblight[i] <- leafblight[i] + rnorm(1, -SNP_effects[j], 0.01)
    }
    
    # if the minor allele occurs homozygous, increase the leafblight
    if (causal_snp[i] == 2) {
      leafblight[i] <- leafblight[i] + rnorm(1, SNP_effects[j], 0.01)
    }
  }
}

for(j in (ncol(G_causal_leafblight)/2+1):ncol(G_causal_leafblight)){
  
  causal_snp <- G_causal_leafblight[,j]
  
  for(i in 1:n) {
    
    # if the major allele occurs homozygous, increase the leafblight
    if (causal_snp[i] == 0) {
      leafblight[i] <- leafblight[i] + rnorm(1, SNP_effects[(ncol(G_causal_leafblight)+1)-j], 0.01)
    }
    
    # if the minor allele occurs homozygous, reduce the leafblight
    if (causal_snp[i] == 2) {
      leafblight[i] <- leafblight[i] + rnorm(1, -SNP_effects[(ncol(G_causal_leafblight)+1)-j], 0.01)
    }
  }
}

# Round for ordinal data
leafblight <- round(leafblight)

# Ensure range between 1 and 9
leafblight[leafblight<1] <- 1
leafblight[leafblight>9] <- 9

leafblight <- factor(leafblight, 
                    levels=sort(unique(leafblight)), 
                    ordered = TRUE)




# Simulate maturity class ####

## Create causal SNPs ####
# Let us create 4 SNPs that will be causing differences in the maturity class
# These 4 SNPs will not be associated with each other

set.seed(123)

n_causal <- 4
maf_causal_maturityclass <- runif(n_causal, 0.05, 0.5)

G_causal_maturityclass <- matrix(
  rbinom(n * n_causal, 2, prob = rep(maf_causal_maturityclass, each = n)),
  nrow = n,
  ncol = n_causal
)

# Rename causal SNPs
colnames(G_causal_maturityclass) <- paste0(
  "SNP_MAT_",
  sprintf("%02d", 1:ncol(G_causal_maturityclass))
)

## Simulate maturity class data ####

maturityclass <- rep(3, n)

set.seed(123)

# simulate marker effects
SNP_effects <- seq(1, 0.5, length.out = ncol(G_causal_maturityclass)/2)

for(j in 1:(ncol(G_causal_maturityclass)/2)){
  
  causal_snp <- G_causal_maturityclass[,j]
  
  for(i in 1:n) {
    
    # if the major allele occurs homozygous, reduce the maturityclass
    if (causal_snp[i] == 0) {
      maturityclass[i] <- maturityclass[i] + rnorm(1, -SNP_effects[j], 0.5)
    }
    
    # if the minor allele occurs homozygous, increase the maturityclass
    if (causal_snp[i] == 2) {
      maturityclass[i] <- maturityclass[i] + rnorm(1, SNP_effects[j], 0.5)
    }
  }
}

for(j in (ncol(G_causal_maturityclass)/2+1):ncol(G_causal_maturityclass)){
  
  causal_snp <- G_causal_maturityclass[,j]
  
  for(i in 1:n) {
    
    # if the major allele occurs homozygous, increase the maturityclass
    if (causal_snp[i] == 0) {
      maturityclass[i] <- maturityclass[i] + rnorm(1, SNP_effects[(ncol(G_causal_maturityclass)+1)-j], 0.5)
    }
    
    # if the minor allele occurs homozygous, reduce the maturityclass
    if (causal_snp[i] == 2) {
      maturityclass[i] <- maturityclass[i] + rnorm(1, -SNP_effects[(ncol(G_causal_maturityclass)+1)-j], 0.5)
    }
  }
}

# Round for ordinal data
maturityclass <- round(maturityclass)

# Ensure range between 1 and 5
maturityclass[maturityclass<1] <- 1
maturityclass[maturityclass>5] <- 5



# Converting classes 
maturityclass[maturityclass == 1] <- "Very_Early"
maturityclass[maturityclass == 2] <- "Early"
maturityclass[maturityclass == 3] <- "Mid_Early"
maturityclass[maturityclass == 4] <- "Mid_Late"
maturityclass[maturityclass == 5] <- "Late"

maturityclass <- factor(maturityclass, 
                       levels=c("Very_Early", "Early", "Mid_Early", "Mid_Late", "Late"), 
                       ordered = TRUE)




# Finish all up ####

genotype <- cbind(G_causal_yield, G_causal_leafblight, G_causal_maturityclass)
n_causal <- ncol(genotype)
# The genotype data frame currently contains 36 SNPs 
#  -> 20 SNPs causing yield, 12 SNPs causing leaf blight scoring, 4 SNPs causing maturity class

## Create SNPs in LD with causal SNPs ####
# For each of these 36 causal SNPs, 
# we create 10 SNPs that are in LD with the causal SNPs
ld_per_causal <- 10

G_ld <- matrix(NA, n, n_causal * ld_per_causal)

col_index <- 1

for (j in 1:n_causal) {
  
  causal_snp <- genotype[, j]
  
  for (k in 1:ld_per_causal) {
    
    new_snp <- vector()
    
    for (i in 1:n) {
      
      if (causal_snp[i] == 0) {
        new_snp[i] <- sample(c(0,1,2), 1,
                            prob = c(0.8, 0.1, 0.1))
      }
      
      if (causal_snp[i] == 1) {
        new_snp[i] <- sample(c(0,1,2), 1,
                            prob = c(0.1, 0.8, 0.1))
      }
      
      if (causal_snp[i] == 2) {
        new_snp[i] <- sample(c(0,1,2), 1,
                            prob = c(0.1, 0.1, 0.8))
      }
      
    }
    
    G_ld[, col_index] <- new_snp
    col_index <- col_index + 1
  }
}

# Give column names
colnames(G_ld) <- paste0(
  "SNP_LD_",
  sprintf("%03d", 1:ncol(G_ld))
)

# Combining causal SNPs with LD SNPs
genotype <- cbind(genotype, G_ld)





## Create random SNPs ####
# Currently, the genotype data frame consists of 396 SNPs (36 causal and 360 in LD with causal SNPs)
# Now, the number of SNPs will be increased to 5,000 by adding 4,604 random SNPs to the genotype data frame
n_random <- 5000 - ncol(genotype)
maf_causal_random <- runif(n_random, 0.05, 0.5)

G_random <- matrix(rbinom(n * n_random, 2, prob = rep(maf_causal_random, each = n)),
                  nrow = n, ncol = n_random)

# Rename random SNPs
colnames(G_random) <- paste0("SNP_RND_", sprintf("%04d", 1:n_random))


## Export the results ####

# Create IDs
ID <- paste0("ID_", sprintf("%03d", 1:nrow(genotype)))

# Combine matrices
genotype <- data.frame(ID, genotype, G_random)
phenotype <- data.frame(ID, yield, leafblight, maturityclass)

# Finally, export the data
