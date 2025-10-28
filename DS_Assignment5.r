library(arules)
library(arulesViz)

MentalDisorders <- read.csv(file="/Users/lauren/Desktop/Senior Year/Data Science/Dataset-Mental-Disorders.csv", header=TRUE, sep=",") 
MentalDisorders

# ~~ Data Pre-Processing Steps ~~

# Lists the columns
names(MentalDisorders) <- make.names(names(MentalDisorders))
names(MentalDisorders)

# renames the columns to their correct spelling
rename_map <- c(
  "Anorxia"              = "Anorexia",
  "Optimisim"            = "Optimism",
  "Sleep.dissorder"      = "Sleep.Disorder",
  "Nervous.Break.down"   = "Nervous.Breakdown",
  "Ignore...Move.On"     = "Ignore.Move.On"  
)
names(MentalDisorders) 

# places current column names into vector cn
cn <- names(MentalDisorders)
# iterates through the old names and replaces them with the new column names
cn[cn %in% names(rename_map)] <- unname(rename_map[cn[cn %in% names(rename_map)]])
names(MentalDisorders) <- cn
names(MentalDisorders)

# Removes the unique identifier patient number 
if ("Patient.Number" %in% names(MentalDisorders)) { 
  MentalDisorders$Patient.Number <- NULL
}

# Creates a vector named columns with all of the corrected column names
columns <- c(
  "Sadness","Euphoric","Exhausted","Sleep.Disorder","Mood.Swing",
  "Suicidal.thoughts","Anorexia","Authority.Respect","Try.Explanation",
  "Aggressive.Response","Ignore.Move.On","Nervous.Breakdown",
  "Admit.Mistakes","Overthinking","Sexual.Activity","Concentration",
  "Optimism","Expert.Diagnose"
)

# takes numeric data and categorizes them into bins: Low, Medium, and High
MentalDisorders$Sexual.Activity <- discretize(as.numeric(sub(" From 10", "", MentalDisorders$Sexual.Activity)),
                                   breaks = 3, labels = c("Low", "Medium", "High"))
MentalDisorders$Concentration <- discretize(as.numeric(sub(" From 10", "", MentalDisorders$Concentration)),
                                              breaks = 3, labels = c("Low", "Medium", "High"))
MentalDisorders$Optimism <- discretize(as.numeric(sub(" From 10", "", MentalDisorders$Optimism)),
                                              breaks = 3, labels = c("Low", "Medium", "High"))

# converts character columns to factors (categorical), allowing R to treat columns as categorical variables  
for (col in columns) {
  if (col %in% names(MentalDisorders) && is.character(MentalDisorders[[col]])) {  
    MentalDisorders[[col]] <- as.factor(MentalDisorders[[col]])            
  }
}
MentalDisorders[] <- lapply(MentalDisorders, function(x) if (is.character(x)) factor(x) else x)

# Generates a .csv file so we can check if the data has been pre-processed correctly.
write.csv(MentalDisorders, file = "~/Desktop/Senior Year/Data Science/CleanMentalDisorders.csv", row.names = FALSE)

# Data is converted into transaction data so apriori can be run
MentalDisordersTransactions <- as(MentalDisorders, "transactions")
MentalDisordersTransactions
summary(MentalDisordersTransactions)

# Checks if there are any NA values after Pre-processing steps
colSums(is.na(MentalDisorders))

# ~~ Apriori Algorithm ~~

# attempts: (support = 0.05, confidence = 0.65 -> 161733 rules), (support = 0.10, confidence = 0.70 -> 5479 rules), (support = 0.20, confidence = 0.70 -> 97 rules) 
rules <- apriori(MentalDisordersTransactions, parameter = list(support = .20, confidence = 0.70)) 

# Inspect top rules
inspect(head(sort(rules, by="lift"), 15))
inspect(head(sort(rules, by="confidence"), 15))
summary(rules)

plot(rules)

# Class Association Rule Mining

rules_diag <- apriori(
  MentalDisordersTransactions,
  parameter  = list(minlen = 2, supp = 0.20, conf = 0.70),
  appearance = list(
    rhs     = c("Expert.Diagnose=Normal",
                "Expert.Diagnose=Depression",
                "Expert.Diagnose=Bipolar Type-1",
                "Expert.Diagnose=Bipolar Type-2"),
    default = "lhs"   # everything else stays on the LHS
  ),
  control   = list(verbose = FALSE)
)

inspect(head(sort(rules_diag, by = "lift"), 15))
