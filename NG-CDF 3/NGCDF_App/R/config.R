region_lookup <- tibble::tribble(
  ~County, ~Region,
  "Mombasa", "Coast", "Kwale", "Coast", "Kilifi", "Coast", "Tana River", "Coast",
  "Lamu", "Coast", "Taita Taveta", "Coast",
  "Garissa", "North Eastern", "Wajir", "North Eastern", "Mandera", "North Eastern",
  "Marsabit", "Eastern", "Isiolo", "Eastern", "Meru", "Eastern", "Tharaka Nithi", "Eastern",
  "Embu", "Eastern", "Kitui", "Eastern", "Machakos", "Eastern", "Makueni", "Eastern",
  "Nyandarua", "Central", "Nyeri", "Central", "Kirinyaga", "Central", "Murang'a", "Central",
  "Kiambu", "Central",
  "Turkana", "Rift Valley", "West Pokot", "Rift Valley", "Samburu", "Rift Valley",
  "Trans Nzoia", "Rift Valley", "Uasin Gishu", "Rift Valley", "Elgeyo Marakwet", "Rift Valley",
  "Nandi", "Rift Valley", "Baringo", "Rift Valley", "Laikipia", "Rift Valley",
  "Nakuru", "Rift Valley", "Narok", "Rift Valley", "Kajiado", "Rift Valley",
  "Kericho", "Rift Valley", "Bomet", "Rift Valley",
  "Kakamega", "Western", "Vihiga", "Western", "Bungoma", "Western", "Busia", "Western",
  "Siaya", "Nyanza", "Kisumu", "Nyanza", "Homa Bay", "Nyanza", "Migori", "Nyanza",
  "Kisii", "Nyanza", "Nyamira", "Nyanza",
  "Nairobi", "Nairobi"
)

boundary_source <- "https://github.com/wmgeolab/geoBoundaries/raw/9469f09/releaseData/gbOpen/KEN/ADM1/geoBoundaries-KEN-ADM1.geojson"

indicator_dictionary <- tibble::tribble(
  ~indicator, ~definition, ~denominator, ~unit, ~quality_note,
  "Allocation", "Annual NG-CDF allocation value.", "None", "Ksh", "Source from annual allocation columns.",
  "VOTERS", "Registered voters attached to the constituency record.", "None", "People", "Missing values are excluded in per-capita ratios.",
  "Allocation_per_1000_Voters", "Allocation divided by voters multiplied by 1,000.", "Registered voters", "Ksh per 1,000 voters", "Undefined for missing/zero voters.",
  "Need_Adjusted_Ratio", "Observed allocation divided by voter-share expected allocation in same year and peer pool.", "Expected allocation by voter share", "Ratio", "Descriptive benchmark only, not a fairness proof."
)
