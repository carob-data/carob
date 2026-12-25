# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# formulation: carrier of the biopesticide ("water" or "oil")
# isolate: code of the isolate of the entomopathogenic fungus
# week: weeks after treatment (0 is the count before treatment)

carob_script <- function(path) {

"
Performance of Beauveria bassiana and Metarhizium anisopliae based biopesticide formulations under field conditions (2023)

The project aims to develop environmentally friendly management strategies to enable continued banana-plantain production in areas affected by banana bunchy top disease, by targeting the banana aphid which is the primary vector.
"

issues <- "
	83% of the counts in weeks 1 to 4 (463 of 560, control excluded) are the same in the dry and the rainy season.
	This includes 9 complete columns of 20 plants; the counts of one season must be a copy. Ask the authors.
	The location of the field in Cameroon is not in the dataset; the coordinates are those of the country.
	The crop is not in the data; it is assumed to be plantain (the description has \"banana-plantain\").
	The concentration of the spores lost its exponent in the file (\"3.2x 10?\"), therefore it is not included.
	The product and rate of the chemical insecticide are not given.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	There is one record per plant; the weekly counts of aphids are in the long table.
	The date is the year of the experiment; the planting date is not known.
	MIITAC6.2.2 is Metarhizium anisopliae; BIITAC6.2.2 and BIITAC10.3.3 are Beauveria bassiana (doi:10.1371/journal.pone.0310746).
	doi:10.25502/n9ys-ek14/d has the same treatments in 2024.
	Not processed: Concentration.
"

	uri <- "doi:10.25502/yv51-k695/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "Plant Health Initiative",
		design = "3 fungal isolates in 2 formulations (water, oil), an untreated control and a chemical insecticide; 20 repetitions in the dry and the rainy season",
		data_type = "experiment",
		treatment_vars = "insecticide_product;isolate;formulation",
		response_vars = "pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "field-assessment-2023.csv"]
	r <- read.csv(f)

	isolate <- trimws(r$isolate)
	form <- tolower(substr(trimws(r$Formulation), 1, 3))
	form <- c("wat" = "water", "oil" = "oil")[form]
	fungus <- grepl("IITAC", isolate)
	season <- c("Dry" = "dry", "Raining" = "wet")[trimws(r$season)]

	products <- c("Control" = "none", "INSECTICIDE" = "unknown", "MIITAC6.2.2" = "metarhizium anisopliae",
		"BIITAC6.2.2" = "beauveria bassiana", "BIITAC10.3.3" = "beauveria bassiana")

	d <- data.frame(
		record_id = 1:nrow(r),
		country = "Cameroon",
		latitude = 4.61255,
		longitude = 13.15358,
		geo_from_source = FALSE,
		geo_uncertainty = 200000,
		geo_source = "dataset coverage metadata (country)",
		date = as.character(r$Year),
		season = season,
		trial_id = paste(r$Year, season, sep = "_"),
		rep = r$Repetition,
		crop = "plantain",
		yield_part = "fruit",
		treatment = ifelse(fungus, paste(isolate, "in", form), tolower(isolate)),
		insecticide_used = isolate != "Control",
		insecticide_product = products[isolate],
		isolate = ifelse(fungus, isolate, "none"),
		formulation = ifelse(fungus, form, "none"),
		stress = "pests",
		on_farm = NA,
		is_survey = FALSE
	)

	counts <- r[c("Initial_count", "week1", "week2", "week3", "week4")]
	dd <- data.frame(
		record_id = rep(d$record_id, 5),
		date = rep(d$date, 5),
		week = rep(0:4, each = nrow(d)),
		pest_species = "Pentalonia nigronervosa",
		pest_incidence = unlist(counts, use.names = FALSE)
	)

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
