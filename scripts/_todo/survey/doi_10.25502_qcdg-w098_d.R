# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# host_plant: species of the plant on which the aphids were counted
# sample_position: position of the sample ("within field" or "outside field")
# border: number of the field border (1 to 4)
# border_distance: distance from the border of the field (m)
# pest_stage: form of the pest ("apterous" or "alate")

carob_script <- function(path) {

"
BBTD containment by phytosanitation of infected plants in Cameroon

Banana and plantain (Musa spp.) contribute to livelihood and income in Central Africa, they are amongst,the most important food crops. BBTDwere first reported in Cameroon in 2009, Under the BBTV Alliance for banana bunchy top disease control in Africa, works were done on (1) characterization of banana farming system in BBTD affected area, (2) assessment of disease effect on farm, (3) Evaluation of the reduction in BBTD incidence after rouging and subsequent follow up visits (4) assessment of the effect of farming system on phytosanitation of BBTV infected mats and implication on BBTD management in smallholder farms in three locations in BBTD endemic area of South Cameroon.This work showed that, three sources of seeds; existing fields, buying from neighbor fields or village, and Extension service were identified with existing field as the main source of plantain seeds without any insurance of phytosanitary quality. The most frequent or popular varieties are AAB plantains Ebang, Essong and Elat, all susceptible to BBTD. Three type of farms were identified during this work; household, fallow and forest farms. BBTD incidence is greater in Mengama than Abang Minko’o and Nlono; The reinfection rate was progressively slow down with the increase of number of follow-up visit, while the lowest reinfection rate was obtained in the forest farms in low BBTD pressure area. In general, phytosanitation has contributed to reduce BBTD incidence in all the three locations and types of fields. Reduction in BBTD incidence achieved but 100% reduction was limited to fewer fields Reduction in BBTD incidence easily achieved in low disease pressure area. Frequent follow-up visits are needed for phytosanitation to be effective for BBTD control in Cameroon.
"

issues <- "
	The description is about removing plants with bunchy top disease, but the data only have aphid counts.
	There is no yield, variety or planting date.
	The species of aphid is not given.
	The number of plants per sample is not given.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	There is one record per plantain field; the aphid counts on plants in and around the field are in the long table.
	The 53 rows of the samples around fields without a host plant and a count, and the 15 empty rows, were left out.
	ID 1 of the samples around fields was left out as it has no host plant.
	Not processed: total aphids (the sum of apterous and alate) and the percentage of alates.
	In the within-field data the total of ID 297 is on the row of ID 296.
	Not processed: host-plant-inventory.csv (23 rows), as the size of the quadrats and the fields are not given.
"

	uri <- "doi:10.25502/qcdg-w098/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "BBTV mitigation: Community Management in Nigeria and Screening Wild Banana Progenitors for Resistance",
		design = "survey of aphids on plantain and other host plants in and around plantain fields in 3 villages",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "aphid-within-field.csv"]
	f2 <- ff[basename(ff) == "aphid-around-field.csv"]
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r2 <- r2[trimws(r2$Host_plant) != "" & !is.na(r2$Total_aphids), ]

	s <- carobiner::bindr(
		data.frame(location = trimws(r1$Locality), field = r1$Field, date = as.character(r1$Year),
			host_plant = trimws(r1$Host_plant), sample_position = "within field",
			apterous = r1$apterous_aphids, alate = r1$alate_aphids),
		data.frame(location = trimws(r2$Locality), field = r2$Field, date = as.character(r2$Year),
			host_plant = trimws(r2$Host_plant), sample_position = "outside field",
			border = as.character(r2$Border), border_distance = r2$Distance_m,
			apterous = r2$Apterous_aphids, alate = r2$Alate_aphids)
	)
	plot_id <- paste(s$location, s$field, sep = "_")

	d <- unique(data.frame(plot_id = plot_id, location = s$location))
	d$record_id <- 1:nrow(d)

	geo <- data.frame(
		location = c("Abang Minko'o", "Mengama", "Nlono"),
		latitude = c(2.3333, 2.3488, 2.3333),
		longitude = c(11.4333, 11.5572, 11.4000)
	)
	d <- cbind(d, geo[match(d$location, geo$location), -1])
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "Mapcarta/GeoView"
	d$country <- "Cameroon"
	d$adm1 <- "Sud"
	d$adm2 <- "Vallée-du-Ntem"
	years <- tapply(s$date, plot_id, function(i) paste(sort(unique(i)), collapse=";"))
	d$date <- as.vector(years[d$plot_id])
	d$crop <- "plantain"
	d$yield_part <- "fruit"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$stress <- "pests"

	base <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		s[c("date", "host_plant", "sample_position", "border", "border_distance")],
		pest_species = "aphid"
	)
	dd <- rbind(
		data.frame(base, pest_stage = "apterous", pest_incidence = s$apterous),
		data.frame(base, pest_stage = "alate", pest_incidence = s$alate)
	)
	dd <- dd[!is.na(dd$pest_incidence), ]

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
