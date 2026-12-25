# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tuber_storage: whether the tubers were tested shortly after harvest ("fresh") or after storage ("stored").
# variety_species: botanical species or subspecies of the variety.
# panelist: identifier of a member of a (trained) sensory panel.
# sensory_sourness, sensory_bitterness, sensory_sweetness, sensory_potato_flavor, sensory_tastiness, sensory_texture:
#   panel scores of boiled tubers on an unstructured scale from 0 to 10.

carob_script <- function(path) {

"
Dataset for: Sensory analysis of boiled potato samples from wild species, landraces and modern varieties.

15 native potato cultivars,  15 improved native potato hybrids, 29 advanced tetraploid breeding lines or cultivars and 4 wild Solanum accessions were planted in the field in 2015, in Huancavelica, Peru. The harvest was divided for immediate analysis (fresh) and analysis after a four month storage period (stored). The potatoes were boiled and peeled before serving. A trained panel of 15 people (6 women, 9 men) evaluated the sensory attributes sourness, bitterness, sweetness, potato flavour (tastiness), savouriness and texture (mealiness) on an unstructured interval scale, ranging from 0 till 10.
"

issues <- "
	The abstract has savouriness as an attribute; the data have tastiness instead (sensory_tastiness).
	Some scores are slightly above 10, the maximum of the scale.
"

notes <- "
	Missing: yield, fertilizer, irrigation, on_farm, and exact planting and harvest dates.
	Only the department is known, so the coordinates are those of the town of Huancavelica.
	d has one record per variety and storage treatment (two for wild accessions); the panel scores are in long.
	yield_moisture is from the dry matter content of fresh samples (mean of two), so not given for stored tubers.
	The second dry matter value of CIP311420.014 (49.9%; the first is 20.6%) is considered an error and not used.
	NOT PROCESSED: background (parentage) of the genotypes and the sample sequence number (N).
"

	uri <- "doi:10.21223/6OVZJC"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = "doi:10.1016/j.jfca.2022.104934",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;tuber_storage",
		response_vars = "sensory_sourness;sensory_bitterness;sensory_sweetness;sensory_potato_flavor;sensory_tastiness;sensory_texture",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "Dataset Sensory Analysis - data.xlsx"]
	f2 <- ff[basename(ff) == "Dataset Sensory Analysis - genotypes.xlsx"]
	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2, na=c("", "na"))

	species <- c(SOLSTN="Solanum stenotomum", SOLGON="Solanum goniocalyx", SOLPHU="Solanum phureja",
		"S. candolleanum"="Solanum candolleanum", "S. multiinterruptum"="Solanum multiinterruptum", "S. tacnaense"="Solanum tacnaense")
	DM2 <- r2[["Post harvest Dry matter Rep II (%)"]]
	DM2[r2$Genotype == "CIP311420.014"] <- NA

	geno <- data.frame(
		sample = r2[["Sample code"]],
		variety = r2$Genotype,
		variety_species = species[r2[["Specie name"]]],
		flesh_color = r2[["Tuber flesh predominant color"]],
		yield_moisture = 100 - rowMeans(cbind(r2[["Post harvest Dry matter Rep I (%)"]], DM2), na.rm=TRUE)
	)

	# only the wild accessions have replicates
	r1$rep[r1$rep == "-"] <- "rep-1"

	d <- unique(r1[, c("sample", "potato_type", "post_harvest", "rep")])
	d$record_id <- 1:nrow(d)
	key <- d

	d <- data.frame(
		record_id = d$record_id,
		sample = d$sample,
		variety_type = gsub("_", " ", d$potato_type),
		tuber_storage = ifelse(d$post_harvest == "fresh", "fresh", "stored"),
		rep = as.integer(gsub("rep-", "", d$rep))
	)
	d <- merge(d, geno, by="sample")
	d$sample <- NULL
	d$yield_moisture[d$tuber_storage == "stored" | is.nan(d$yield_moisture)] <- NA
	d$treatment <- paste(d$variety, d$tuber_storage)

	d$country <- "Peru"
	d$adm1 <- "Huancavelica"
	d$location <- "Huancavelica"
	d$latitude <- -12.787
	d$longitude <- -74.973
	d$geo_uncertainty <- 5000
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$trial_id <- "Huancavelica_2015"
	d$planting_date <- "2015"
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$is_survey <- FALSE

	# scores to one column per attribute
	r1 <- merge(r1, key)
	dlong <- reshape(r1[, c("record_id", "panelist", "attribute", "data")], direction="wide",
		idvar=c("record_id", "panelist"), timevar="attribute")
	dlong <- data.frame(
		record_id = dlong$record_id,
		panelist = dlong$panelist,
		sensory_sourness = dlong$data.sourness,
		sensory_bitterness = dlong$data.bitterness,
		sensory_sweetness = dlong$data.sweetness,
		sensory_potato_flavor = dlong$data.potato_flavour,
		sensory_tastiness = dlong$data.tastiness,
		sensory_texture = dlong$data.texture
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
