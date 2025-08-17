adlib <- read.csv("adlib_2025.csv")

library(dplyr)
library(stringr)

# Changing names to be consistent 
# Replace values in all character columns
adlib <- adlib %>%
  mutate(across(where(is.character), ~ str_replace_all(., 
                                                       c("SAMUN" = "MUN", 
                                                         "\\(F\\)" = "FUN", 
                                                         "JVF|JVM|INFANT|JVUNUN" = "JVUN"))))

# Getting rid of unneeded stuff next to FUN
adlib <- adlib %>%
  mutate(across(where(is.character), ~ ifelse(str_detect(., "FUN"), "FUN", .)))

# Rename the column headings 
adlib <- adlib %>%
  rename(Actor1 = ACTOR1, 
         Actor2 = ACTOR2, 
         Recip1 = RECIPIENT)

library(tidyr)

# Tidying up the ID names 
adlib[adlib == "400"] <- "4EE2"
adlib[adlib == "4E2"] <- "4EE2"
adlib[adlib == "5E1"] <- "5EE1"
adlib[adlib == "5E2"] <- "5EE2"
adlib[adlib == "6E6"] <- "6EE6"
adlib[adlib == "9E3"] <- "9EE3"
adlib[adlib == "O4T"] <- "04T"
adlib[adlib == "OU2"] <- "0U2"
adlib[adlib == "2IO"] <- "2I0"
adlib[adlib == "5YO"] <- "5Y0"
adlib[adlib == "6MO"] <- "6M0"
adlib[adlib == "AJO"] <- "AJ0"
adlib[adlib == "CJ2"] <- "CI2"
adlib[adlib == "CSO"] <- "CS0"
adlib[adlib == "DZO"] <- "DZ0"
adlib[adlib == "CSZ"] <- "CS7"
adlib[adlib == "SJ7"] <- "5J7"
adlib[adlib == "9000"] <- "9EE3"

write.csv(adlib, "adlib_clean2025.csv", row.names = FALSE)
          
          
          
          