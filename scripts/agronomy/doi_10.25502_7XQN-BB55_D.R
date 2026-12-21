# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Nutrient omission trials cassava root yield data from Nigeria and Tanzania. ACAI is a 5 year Bill & Melinda Gates Foundation funded project in 5 countries in Africa (Nigeria and Tanzania) providing tailored agronomic advice to small scale cassava growers in the target countries. The project delivers agronomic solutions to improve cassava root yield and quality and the necessary knowledge base and applications for accessing this knowledge to cassava scaling partners and ultimately farmers in the target countries while instituting the necessary capacity and skills for national system scientists to engage in transformative cassava agronomy."

notes <- "
	Trial ACTLTZ002527 (Lindi, Tanzania, 6 rows) had plantingDate 03/03/2017 with Hdate 09/06/2019 (828 days); corrected 1-year typo to 2018-03-03 (463 days), matching neighboring Lindi trials (ACTLTZ002524, ACTLTZ002526, ACTLTZ002696, ACTLTZ002697) planted Jan-Mar 2018 and harvested Mar-May 2019.
	Not reported in source: irrigated, yield_moisture (rootYield_t_ha does not state fresh vs dry).
"

	uri <- "doi:10.25502/7XQN-BB55/D"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project="ACAI",
		publication=NA,
		data_organization="IITA",
		carob_contributor="Robert Hijmans",
		carob_effort=NA,
		carob_date="2023-07-07",
		data_type="on-farm experiment",
		response_vars="yield",
		treatment_vars="N_fertilizer;P_fertilizer;K_fertilizer;Ca_fertilizer;Mg_fertilizer;S_fertilizer;Zn_fertilizer;B_fertilizer"
	)

	f <- ff[tolower(basename(ff)) == "acai_fr_forckan_2022.csv"]
	r <- read.csv(f)

	d <- data.frame(
		record_id=r$ID,
		trial_id=r$trial_ID,
		country=r$Country,
		adm1=r$State_Region,
		adm2=r$LGA_District,
		longitude=r$lon,
		latitude=r$lat,
		geo_from_source=TRUE,
		crop="cassava",
		planting_date=as.character(as.Date(r$plantingDate, "%d/%m/%Y")),
		harvest_date=as.character(as.Date(r$Hdate, "%d/%m/%Y")),
		treatment=r$treat,
		yield_part="roots",
		yield=r$rootYield_t_ha * 1000
	)
	# Fix verifiable 1-year typo on ACTLTZ002527 (neighboring Lindi trials planted Jan-Mar 2018, harvested Mar-May 2019)
	d$planting_date[d$trial_id == "ACTLTZ002527" & d$planting_date == "2017-03-03"] <- "2018-03-03"

	# according to forthcoming paper; correspondence with P. Pypers
	x <- data.frame(
		treatment=c("CON", "half_NPK", "NK", "NP", "NPK", "NPK_micro", "PK"),
		N_fertilizer=c(0, 75, 150, 150, 150, 150, 0),
		P_fertilizer=c(0, 20, 0, 40, 40, 40, 40),
		K_fertilizer=c(0, 90, 180, 0, 180, 180, 180),
		Ca_fertilizer=c(0, 0, 0, 0, 0, 10, 0),
		Mg_fertilizer=c(0, 0, 0, 0, 0, 10, 0),
		S_fertilizer=c(0, 0, 0, 0, 0, 17, 0),
		Zn_fertilizer=c(0, 0, 0, 0, 0, 5, 0),
		B_fertilizer=c(0, 0, 0, 0, 0, 1, 0),
		fertilizer_type=c("none", "urea; TSP; KCl", "urea; KCl", "urea; TSP", "urea; TSP; KCl", "urea; TSP; KCl; CaCO3; MgSO4; ZnSO4; H3BO3", "TSP; KCl")
	)

	d <- merge(d, x, all.x=TRUE, by="treatment")
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(meta, d, path=path, notes=notes)
}

