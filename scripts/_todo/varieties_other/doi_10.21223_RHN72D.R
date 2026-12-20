# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# origin_latitude: accession collecting-site latitude (decimal degrees).
# origin_longitude: accession collecting-site longitude (decimal degrees).
# origin_elevation: accession collecting-site elevation (m).
# yield_plant: seed yield per plant (g/plant).
# pods_per_plant: total number of pods per plant.

carob_script <- function(path) {

"
Dataset for: Phenotypic characterization of 142 Tarwi accessions using agro-morphological cualitiative traits.

Tarwi (Lupinus mutabilis S.) is a legume native to the andes that stands out for its nutritional value and potential in food security programs. In the experimental fields of the National Institute of Agrarian Innovation (INIA) - Santa Ana, in the period from 2022 to 2023, 140 accessions from the INIA national collection of Tarwi germoplasm were evaluated, along with 2 reference cultivars, 'INIA 445 Masacan-chino' and 'Andenes 90', selected for their high adaptation and genetic stability. The agromorphological characterization was carried out using 40 qualitative descriptors based on the Lupin descriptors (https://hdl.handle.net/10568/73417).
"

	issues <- "
	No fertilizer rate and no irrigation statement.
	sos/eos/los/mgs are NDVI season metrics, not calendar planting/harvest dates; years 2022-2023 used.
	Qualitative descriptor codes (40 traits) lack category labels in the data table.
	"

	notes <- "
	Tarwi (Lupinus mutabilis) accession trial at INIA Santa Ana (Huancayo), 2022-2023; 140 accessions + 2 check cultivars.
	YPLO is kg/ha (dictionary); YPLA is g/plant; TSWHS is 100-seed weight (g) converted to seed_weight (*10).
	Latitude/longitude/altitude in the file are accession collecting sites (variety_origin coords), not the Santa Ana trial.
	Trial site coordinates are approximate for INIA Santa Ana, Huancayo.
	Missing: irrigated, N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture.
	Not processed: 02_Frequency of QC.xlsx: qualitative score frequencies, not one row per accession.
	Not processed: Qualitative descriptor codes (flower/stem/seed colour and related 1-10 scores) without state labels.
	Not processed: sos, eos, los, mgs (NDVI metrics); Cluster.
	Not processed: 03_Data_dictionary.xlsx: codebook only.
	"

	uri <- "doi:10.21223/RHN72D"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP;INIA",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;seed_weight;harvest_days;flowering_days",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 50,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Data_Tarwi_accesions.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	names(r) <- trimws(names(r))

	variety <- trimws(as.character(r[["PER CODE"]]))
	# checks named in the abstract
	vtype <- ifelse(grepl("Masacan|Andenes", variety, ignore.case=TRUE), "check", NA_character_)

	d <- data.frame(
		trial_id = "SantaAna_tarwi_2022",
		country = "Peru",
		adm1 = "Junín",
		adm2 = "Huancayo",
		location = "Santa Ana",
		# approximate INIA Santa Ana (Huancayo) station; not Dataverse coverage as source GPS
		latitude = -12.01177,
		longitude = -75.22156,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "approximate; INIA Santa Ana, Huancayo",
		planting_date = "2022",
		harvest_date = "2023",
		crop = "tarwi",
		variety = variety,
		variety_code = variety,
		variety_type = vtype,
		treatment = variety,
		origin_latitude = as.numeric(r$Latitude),
		origin_longitude = as.numeric(r$Longitude),
		origin_elevation = as.numeric(r$Altitude),
		yield = as.numeric(r$YPLO),
		yield_plant = as.numeric(r$YPLA),
		yield_part = "seed",
		yield_moisture = as.numeric(NA),
		yield_isfresh = NA,
		# TSWHS is 100-seed weight (g) -> *10 for 1000-seed weight
		seed_weight = as.numeric(r$TSWHS) * 10,
		pod_length = as.numeric(r$PLMS),
		pod_width = as.numeric(r$PWMS),
		pods_per_plant = as.numeric(r$TNPP),
		flowering_days = as.numeric(r$DF),
		harvest_days = as.numeric(r$DH),
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		stringsAsFactors = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
