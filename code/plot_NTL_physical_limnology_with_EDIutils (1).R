

library(EDIutils)
library(readr)
library(ggplot2)


# Get the newest revision number for a data package
scope <- "knb-lter-ntl"
identifier <- "29"
revision <- list_data_package_revisions(scope, identifier, filter = "newest")
package_id <- paste(scope, identifier, revision, sep = ".")

# Downloading an individual data entity requires the entity ID
entity_names <- read_data_entity_names(package_id)
entity_id <- entity_names$entityId[
  entity_names$entityName == "Physical Limnology of the North Temperate Lakes Primary Study Lakes"
]

# Download the raw data (bytes) and parse with read_csv
raw_bytes <- read_data_entity(package_id, entity_id)
data <- read_csv(file = raw_bytes)

# Plot box plots of wtemp for each lakelid using ggplot2
ggplot(data, aes(x = lakeid, y = wtemp, fill = lakeid)) +
  geom_boxplot(color = "black") +
  labs(title = "Box Plot of Water Temperature by Lake ID",
       x = "Lake ID",
       y = "Water Temperature (°C)") +
  theme_minimal() +
  theme(legend.position = "right") +
  guides(fill = guide_legend(title = "Lake ID"))

# Save to file
ggsave("wtemp_boxplot_by_lakeid.png", width = 8, height = 6)

