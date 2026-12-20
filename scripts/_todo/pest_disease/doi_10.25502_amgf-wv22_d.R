# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_count: number of plants in the plot (NbrePlante)
# flower_count: number of flowers counted per plot on the harvest date (NbreFleur)
# fruit_count: number of harvested fruits per plot on the harvest date (NbreFruit)
# fruit_damaged: number of pest-damaged fruits per plot on the harvest date (Fruit_attaq)
# fruit_weight: total harvested fruit weight per plot on the harvest date, g (pds_ttl_frt_g)
# fruit_length: individual fruit length, unit not stated (likely cm; L1-L5)
# fruit_diameter: individual fruit diameter (or circumference), unit not stated (likely cm; D1-D5)
# fruit_punctures: number of insect punctures on the individual fruit (P1-P5)

carob_script <- function(path) {

"
Effect of neem seed oil on insect pests of cucumber and squash and yield

Preliminary testing of plant extracts as insecticides in organic cultivation
"

	issues <- "
	No plot area or plant spacing, so per-harvest fruit weight (g) cannot be converted to kg/ha yield.
	Neem seed oil concentration/rate, spray schedule, and fertilizer/irrigation management are not in the dataset.
	Confirm exact IITA trial pad; Nkolbisson station coords used (geo_from_source = FALSE).
	Units of fruit length (L1-L5) and diameter (D1-D5) are not stated; D values nearly equal length, suggesting circumference (cm).
	Pest species causing fruit punctures (likely tephritid fruit flies; companion doi:10.25502/y7q6-rn92/d) are not identified here.
	"

	notes <- "
	Missing: yield, yield_moisture, irrigated, planting_date, N_fertilizer, P_fertilizer, K_fertilizer
	Repeated harvests on cucumber and squash across 14 dates (12 Jul–22 Aug 2016; 13 harvest dates per crop), 4 replicates, neem seed oil vs untreated control in Yaoundé, Cameroon.
	Each d row is one plot on one harvest date; long dd holds individual fruit measurements (order 1-5) linked by record_id.
	Dictionary shifts fruit column names by one (L2-L6 for fruits 1-5); CSV uses L1-L5.
	Coordinates hard-coded to IITA-Cameroon Nkolbisson; CKAN coverage (3.84803, 11.50208) not used as source GPS.
	Not processed: None (all measurement columns processed; only row counter SN and codebook omitted).
	"

	uri <- "doi:10.25502/amgf-wv22/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Enhancing horticultural productivity, incomes and livelihoods through integrated management of aphid pests on vegetables in sub-Saharan Africa",
		design = "4 replicates; neem seed oil versus untreated control on cucumber and squash; repeated harvests",
		data_type = "experiment",
		treatment_vars = "insecticide_used;insecticide_product",
		response_vars = "fruit_weight;fruit_damaged;fruit_punctures",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "yield-data_effects-of-neem-seed-oil-against-pests-and-d.csv"]
	r <- read.csv(f, check.names=FALSE, fileEncoding="latin1")
	repcol <- grep("tition$", names(r), value=TRUE)

	tr <- tolower(trimws(r$traitement))
	treatment <- ifelse(grepl("^non", tr), "control", ifelse(grepl("^trait", tr), "neem seed oil", tr))
	crop <- ifelse(r$Culture == "Concombre", "cucumber",
		ifelse(r$Culture == "Courgette", "squash", tolower(trimws(r$Culture))))
	hdate <- as.character(as.Date(r$Date, "%d/%m/%Y"))

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = "1",
		plot_id = paste(crop, gsub(" ", "_", treatment), r[[repcol]], sep="_"),
		country = "Cameroon",
		adm1 = "Centre",
		location = "Nkolbisson",
		latitude = 3.86318,
		longitude = 11.46177,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "IITA-Cameroon Nkolbisson station",
		crop = crop,
		treatment = treatment,
		insecticide_used = treatment == "neem seed oil",
		# azadirachtin is the active ingredient of neem seed oil
		insecticide_product = ifelse(treatment == "neem seed oil", "azadirachtin", "none"),
		rep = as.integer(r[[repcol]]),
		date = hdate,
		harvest_date = hdate,
		plant_count = as.integer(r$NbrePlante),
		flower_count = as.integer(r$NbreFleur),
		fruit_count = as.integer(r$NbreFruit),
		fruit_damaged = as.integer(r$Fruit_attaq),
		fruit_weight = as.numeric(r$pds_ttl_frt_g),
		stress = "pests",
		on_farm = NA,
		is_survey = FALSE,
		yield_part = "fruit"
	)

	pieces <- vector("list", 5)
	for (i in 1:5) {
		L <- as.numeric(r[[paste0("L", i)]])
		D <- as.numeric(r[[paste0("D", i)]])
		P <- as.integer(r[[paste0("P", i)]])
		keep <- (!is.na(r$NbreFruit) & r$NbreFruit >= i) |
			(!is.na(L) & L > 0) | (!is.na(D) & D > 0) | (!is.na(P) & P > 0)
		pieces[[i]] <- data.frame(
			record_id = d$record_id[keep],
			order = as.integer(i),
			fruit_length = L[keep],
			fruit_diameter = D[keep],
			fruit_punctures = P[keep]
		)
	}
	dd <- do.call(rbind, pieces)

	carobiner::write_files(path, meta, d, long=dd, issues = issues, notes = notes)
}
