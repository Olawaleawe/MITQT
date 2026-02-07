
getwd()
set.seed(123)   # for reproducibility

# Number of participants
n <- 150

# 1. Age: Between 18 and 70
age <- sample(18:75, n, replace = TRUE)

# 2. Gender: Categories (male, female, non-binary/diverse)
gender <- sample(c("male", "female", "diverse"), n, replace = TRUE, prob = c(0.45, 0.45, 0.1))

# 3. Hair Colour: Categories (blonde, brown, black, red, other)
hair_color <- sample(c("blonde", "brown", "black", "other"), n, replace = TRUE, prob = c(0.25, 0.4, 0.25, 0.05))

# 4. Skin Colour: Categories (light, medium, dark)
skin_color <- sample(c("light", "medium", "dark"), n, replace = TRUE, prob = c(0.55, 0.3, 0.15))

# 5. Relationship Status: Categories (single, in a relationship, married)
relationship_status <- sample(c("single", "Engaged", "married"), n, replace = TRUE, prob = c(0.4, 0.4, 0.2))

# 6. How much does racism impact your daily life? (0-100 scale)
racism_impact <- sample(0:10, n, replace = TRUE)

# 7. Have you ever been stopped by the police? (0, 1, or 2+ times)
police_stop <- sample(c("0 times", "1 time", "2 or more times"), n, replace = TRUE, prob = c(0.6, 0.25, 0.15))

# 8. Are you a migrant? (Yes/No)
migrant_status <- sample(c("Yes", "No"), n, replace = TRUE, prob = c(0.3, 0.7))

# 9. Income: Skewed income values (simulated range for monthly income)
income <- sample(1000:10000, n, replace = TRUE) * rbeta(n, 1, 5)  # Skewed toward lower income

# 10. Education Level: Categories (High School, Bachelor's, Master's, Doctorate)
education <- sample(c("High School", "Bachelor's", "Master's", "Doctorate"), n, replace = TRUE, prob = c(0.2, 0.4, 0.3, 0.1))

# 11. Employment Status: Categories (Employed, Unemployed, Student, Retired)
employment_status <- sample(c("Employed", "Unemployed", "Student", "Retired"), n, replace = TRUE, prob = c(0.6, 0.2, 0.15, 0.05))

# 12. Urban vs. Rural Area: Categories (Urban, Rural)
area_type <- sample(c("Urban", "Rural"), n, replace = TRUE, prob = c(0.75, 0.25))

# 13. Religion: Categories (Christian, Muslim, Other, Not Religious)
religion <- sample(c("Christian", "Muslim", "Other", "Not Religious"), n, replace = TRUE, prob = c(0.4, 0.3, 0.2, 0.1))

# 14. Language Proficiency: Categories (None, Basic, Intermediate, Fluent)
language_proficiency <- sample(c("None", "Basic", "Intermediate", "Fluent"), n, replace = TRUE, prob = c(0.05, 0.2, 0.4, 0.35))

# 15. Number of Friends: Random number between 0 and 100
num_friends <- sample(0:10, n, replace = TRUE)

# 16. Political Orientation: Numeric (0 = left, 10 = right)
political_orientation <- sample(0:3, n, replace = TRUE)

# Create the final dataset
dataset1 <- data.frame(
  ID = 1:n,
  Age = age,
  Gender = gender,
  Hair_Color = hair_color,
  Skin_Color = skin_color,
  Relationship_Status = relationship_status,
  Racism_Impact = racism_impact,
  Police_Stop = police_stop,
  Migrant_Status = migrant_status,
  Income = income,
  Education_Level = education,
  Employment_Status = employment_status,
  Area_Type = area_type,
  Religion = religion,
  Language_Proficiency = language_proficiency,
  Number_of_Friends = num_friends,
  Political_Orientation = political_orientation
)

# Display first few rows
head(dataset1)

# Optionally, save to CSV
# write.csv(dataset1, "Synthetic_racism_dataset.csv", row.names = FALSE)
