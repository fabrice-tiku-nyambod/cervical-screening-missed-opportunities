# Merge the contact table and the conversion table into one.
suppressPackageStartupMessages(library(dplyr))
B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
cv <- readRDS(file.path(B, "data/pooled/conversion.rds"))
t3 <- cv |> arrange(desc(missed)) |>
  transmute(Country = country,
            `Any contact (%)`            = round(contact, 1),
            `Contacts screened (%)`      = round(conv, 1),
            `Reached, not screened (%)`  = round(missed, 1),
            `Coverage now (%)`           = round(current, 1),
            `If 20% converted (%)`       = round(at20, 1),
            `If 50% converted (%)`       = round(at50, 1),
            `Conversion needed for 70%`  = ifelse(need70 > 100, ">100%",
                                            paste0(round(need70), "%")))
write.csv(t3, file.path(B, "out/tables/table3_contact_conversion.csv"),
          row.names = FALSE)
file.remove(file.path(B, "out/tables/table5_conversion.csv"))
cat("merged into table3_contact_conversion.csv\n")
print(as.data.frame(t3), row.names = FALSE)
