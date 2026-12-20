# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# P_level: phosphorus fertilizer treatment level ("p0" = no P, "p1" = with P at unstated rate)
# bnf: total biological nitrogen fixation (kg N/ha)
# bnf_tissue: biological nitrogen fixation in plant tissue (kg N/ha)
# plant_N: pigeon pea shoot N concentration at BNF sampling (%)
# effective_nodules: percentage of effective root nodules (%)


carob_script <- function(path) {

"
On-farm pigeon pea, sole and intercropped with inoculated soybean, with and without phosphorus fertilizer. Sites are Golomoti and Nsipe in Malawi. Africa RISING.
"

	notes <- "
	On-farm pigeon pea sole vs inoculated-soybean intercrop x P level trials in Golomoti, Linthipe, and Nsipe, Malawi (Africa RISING).
	All three CSVs merged by Site + Rep + Treatment No.; grain yield adjusted to 10% moisture (yield_moisture = 10); P_fertilizer = 0 for p0, NA for p1.
	Georeferenced Golomoti (-14.433, 34.600), Linthipe (-14.183, 34.117), and Nsipe (-14.883, 34.733) via gazetteer (geo_from_source = FALSE).
	Missing: Phosphorus rate for p1, planting/harvest dates, and Linthipe grain yield rows (BNF and nodulation only) not reported.
	Not processed: Intermediate plot sample weights (all three data files merged).
"

	uri <- "doi:10.7910/DVN/TROBCF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "LUANAR; MMOA; CIAT",
		publication = NA,
		project = "Africa RISING",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "intercrops;P_level",
		response_vars = "yield;nodule_plant;bnf",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	r1 <- read.csv(ff[basename(ff) == "001_pigeonpeaProductivityParameters_PPBNF.csv"], check.names=FALSE)
	r2 <- read.csv(ff[basename(ff) == "002_pigeonpeaProductivityParameters_Nodulation.csv"], check.names=FALSE)
	r3 <- read.csv(ff[basename(ff) == "003_pigeonpeaProductivityParameters_PPgrainYield.csv"], check.names=FALSE)

	r1 <- r1[r1$Site %in% c("Golomoti", "Linthipe", "Nsipe"), ]
	r2 <- r2[r2$Site %in% c("Golomoti", "Linthipe", "Nsipe"), ]
	r3 <- r3[r3$Site %in% c("Golomoti", "Linthipe", "Nsipe"), ]

	d1 <- data.frame(
		Site = r1$Site,
		Rep = as.integer(r1$Rep),
		trt_no = as.integer(r1[["Treatment No."]]),
		Csystem = trimws(r1$Csystem),
		P_level = tolower(trimws(r1$plevel)),
		treatment = trimws(r1[["Treatment Description"]]),
		variety = trimws(r1$Variety),
		plant_N = as.numeric(r1[["plant N concentration (%)"]]),
		bnf_tissue = as.numeric(r1[["BNF plant tissue (kgha-1)"]]),
		bnf = as.numeric(r1[["BNF (kgha-1)"]])
	)
	d2 <- data.frame(
		Site = r2$Site,
		Rep = as.integer(r2$Rep),
		trt_no = as.integer(r2[["Treatment No."]]),
		nodule_plant = as.numeric(r2[["ave no. nod per plant"]]),
		effective_nodules = as.numeric(r2[["% effective nodules"]])
	)
	d3 <- data.frame(
		Site = r3$Site,
		Rep = as.integer(r3$Rep),
		trt_no = as.integer(r3[["Treatment No."]]),
		yield = as.numeric(r3[["Grain Yield (Kg/ha)"]]),
		dmy_residue = as.numeric(r3[["dry biomass (kgha-1)"]]),
		dmy_total = as.numeric(r3[["total dry matter yield (kgha-1"]]),
		harvest_index = as.numeric(r3[["Harvest Index"]]) * 100
	)

	m <- merge(d1, d2, by=c("Site", "Rep", "trt_no"), all=TRUE)
	m <- merge(m, d3, by=c("Site", "Rep", "trt_no"), all=TRUE)

	geo <- data.frame(
		Site = c("Golomoti", "Linthipe", "Nsipe"),
		adm1 = c("Dedza", "Dedza", "Ntcheu"),
		latitude = c(-14.433, -14.183, -14.883),
		longitude = c(34.600, 34.117, 34.733)
	)
	m <- merge(m, geo, by="Site", all.x=TRUE)

	inter <- m$Csystem == "pigeonpea/soybean"

	d <- data.frame(
		country = "Malawi",
		adm1 = m$adm1,
		trial_id = m$Site,
		location = m$Site,
		latitude = m$latitude,
		longitude = m$longitude,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		plot_id = paste(m$Site, m$Rep, m$trt_no, sep="_"),
		rep = m$Rep,
		crop = "pigeon pea",
		variety = m$variety,
		yield_part = "seed",
		treatment = m$treatment,
		P_level = m$P_level,
		intercropped = inter,
		intercrops = ifelse(inter, "soybean", "none"),
		P_fertilizer = ifelse(m$P_level == "p0", 0, NA_real_),
		yield = m$yield,
		yield_moisture = ifelse(!is.na(m$yield), 10, NA_real_),
		dmy_residue = m$dmy_residue,
		dmy_total = m$dmy_total,
		harvest_index = m$harvest_index,
		nodule_plant = m$nodule_plant,
		effective_nodules = m$effective_nodules,
		plant_N = m$plant_N,
		bnf_tissue = m$bnf_tissue,
		bnf = m$bnf,
		on_farm = TRUE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, notes=notes)
}
