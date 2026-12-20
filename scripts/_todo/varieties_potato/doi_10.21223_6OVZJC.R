# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# storage_: post-harvest state ("fresh" or "after_storage").
# sample_code_: sample identifier linking to genotype table.
# panelist_: trained panelist identifier.
# session_: sensory evaluation session identifier.
# attribute_: sensory attribute evaluated (sourness, bitterness, sweetness, potato flavour, savouriness, texture).
# sensory_score_: unstructured 0-10 panelist score.

carob_script <- function(path) {

"
Dataset for: Sensory analysis of boiled potato samples from wild species, landraces and modern varieties.

15 native potato cultivars,  15 improved native potato hybrids, 29 advanced tetraploid breeding lines or cultivars and 4 wild Solanum accessions were planted in the field in 2015, in Huancavelica, Peru. The harvest was divided for immediate analysis (fresh) and analysis after a four month storage period (stored). The potatoes were boiled and peeled before serving. A trained panel of 15 people (6 women, 9 men) evaluated the sensory attributes sourness, bitterness, sweetness, potato flavour (tastiness), savouriness and texture (mealiness) on an unstructured interval scale, ranging from 0 till 10.
"

	issues <- "
	Huancavelica coordinates (-12.787, -74.973) from gazetteer (geo_from_source = FALSE).
	No yield, fertilizer, irrigation, or exact planting/harvest dates (year 2015 only).
	Genotype dry-matter replicates are genotype-level (2 columns) and not joined to panelist rows.
	"

	notes <- "
	Each row is one panelist score (0-10 scale) for one sensory attribute; variety and flesh_color are joined from genotypes table by sample code.
	Not processed: Dataset Sensory Analysis - genotypes.xlsx: dry matter replicates, species/background, and group.
	Not processed: N column in data table (undefined sequence/count).
	"

	uri <- "doi:10.21223/6OVZJC"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;storage_",
		response_vars = "sensory_score_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Dataset Sensory Analysis - data.xlsx"]
	f2 <- ff[basename(ff) == "Dataset Sensory Analysis - genotypes.xlsx"]
	r <- carobiner::read.excel(f1, na=c("", "NA"))
	r1 <- carobiner::read.excel(f2, na=c("", "NA"))
	names(r) <- trimws(names(r))
	names(r1) <- trimws(names(r1))
	sample <- trimws(as.character(r$sample))
	flesh <- trimws(as.character(r1[["Tuber flesh predominant color"]]))
	flesh[!nzchar(flesh) | tolower(flesh) == "na"] <- NA_character_
	geno <- data.frame(
		sample_code_ = trimws(as.character(r1[["Sample code"]])),
		variety = trimws(as.character(r1$Genotype)),
		flesh_color = flesh
	)
	geno <- geno[!is.na(geno$sample_code_) & !duplicated(geno$sample_code_), ]
	storage <- trimws(as.character(r$post_harvest))
	rp <- sub("^rep-", "", trimws(as.character(r$rep)))
	rp[!grepl("^[0-9]+$", rp)] <- NA_character_

	d <- data.frame(
		trial_id = "Huancavelica_sensory_2015",
		country = "Peru",
		adm1 = "Huancavelica",
		location = "Huancavelica",
		# Huancavelica gazetteer coordinates
		latitude = -12.787,
		longitude = -74.973,
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		planting_date = "2015",
		crop = "potato",
		variety_type = trimws(as.character(r$potato_type)),
		storage_ = storage,
		rep = as.integer(rp),
		sample_code_ = sample,
		panelist_ = trimws(as.character(r$panelist)),
		session_ = trimws(as.character(r$session)),
		attribute_ = trimws(as.character(r$attribute)),
		sensory_score_ = as.numeric(trimws(as.character(r$data))),
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	d <- merge(d, geno, by="sample_code_", all.x=TRUE, sort=FALSE)
	d$variety[is.na(d$variety)] <- d$sample_code_[is.na(d$variety)]
	d$treatment <- paste(d$variety, d$storage_)
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
