# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# community_member: logical, is the head of the household a registered member of the community (comunero)?
# has_offfarm_income: logical, does the household have income from outside the farm?
# labour_source: source of farm labour: family, hired, and/or exchange (ayni or minka)

carob_script <- function(path) {

"
Dataset for: Participatory mapping for long-term monitoring and red listing of cultivated potato populations in La Paz, Bolivia.

Biodiversity sustains a wide variety of genetic traits that are very valuable for the potato's adaption to changing environments and successful cultivation in the future. It is assumed that several factors are threatening biodiversity in the Andes. Without robust baselines and indicators used for reliable time lines, it is impossible to assess diversity loss or increase. Long-term studies in situ are necessary to distinguish short term fluctuation from general tendencies caused by environmental and socio-cultural shifts and to understand ongoing evolutionary principles within the potato genepool. Powerful tools are needed that facilitate the management, evolution and exchange of mainly oral transmitted traditional knowledge. Participatory mapping is such a tool where cognitive spatial knowledge is transformed into maps at grassroots level by trained community members. Local knowledge can be documented in context with social, political, biotic and abiotic factors and if accompanied with comprehensive capacity building and the application of robust indicators will strengthen the cross-generation knowledge exchange and sensitization towards land use shifts, resource dynamics affected by climate and societal related factors and pressure.

Most local farmers practice traditional small scale agriculture with focus on potato production, partly organized in sectoral fellow systems. Because of the high biological diversity, coexistence of wild potato species and the extensive local knowledge owned by the potato farmers, communities of this study site contribute to generate knowledge on dynamics of potato diversity in situ and complement the diversity hotspot network ‘Chirapaq Ñan’ for long-term in situ monitoring of cultivated potato. This dataset contributes to i) elaborate robust baseline to assess spatial and temporal dynamics and distribution ranges of potato diversity within and among fields, families and altitudinal belts, ii) elaborate on the application of utilized diversity indexes for red listing of potato landraces and cultivar types. The dataset contains parcel and community maps, geographic distribution of cultivated potato populations, red listing of potato landraces and cultivar types and supplementary files (surveys, protocols) used for this study.
"

	issues <- "
		There is no table with the potato fields, so there is no variety, area, planting date, or yield.
		The year of the survey is not given.
		The number of potato plots by season (large and small campaign) is zero for all households.
	"

	notes <- "
		One record for each household. The same project has data by field for other sites (Cusco, Huancavelica, Junin, Apurimac, Pasco).
		Household IC-09 was there twice with the same data. One copy is removed.
		Code IC-02 was used for two households. The second is now IC-02b.
		Coordinates are the centroid of the community, computed from the community boundaries (shapefiles) in the dataset.
		Uncertainty is the largest distance from the centroid to the boundary.
		Livestock numbers are in the long table (hhid, animal, heads). Cows and bulls are combined.
		MISSING
		The field maps and the data by field (variety, area, dates, rotation) are not in the dataset for La Paz.
	"

	uri <- "doi:10.21223/P3_PYYPSD"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIP; UPEA; INIAP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Household_Dataset_LaPaz.xlsx"]
	r <- carobiner::read.excel(f, sheet="data", skip=2, na=c("", "NA", "no data", "No data", "xxx"))

	# exact copy of IC-09
	r <- unique(r)
	# two households with the same code
	r$Code[r$Code == "IC-02" & r$Neighborhood == "Centro"] <- "IC-02b"

	d <- data.frame(
		hhid = r$Code,
		country = r$Country,
		adm1 = r$Region,
		location = r$Community,
		age = as.numeric(r$AgeHousHead),
		sex = tolower(r$GenHousHead),
		education = c("No Formal Education"="none", "Incomplete primary"="primary incomplete", "Complete primary"="primary",
			"Incomplete secondary"="secondary incomplete", "Completed secondary"="secondary", "higher education"="higher")[r$EducHousHead],
		hh_size = as.numeric(r$"# Adult_Hous") + as.numeric(r$"# Chil_Hous"),
		hh_child_18 = as.numeric(r$"# Chil_Hous"),
		n_fields = as.integer(r$"Total Plots"),
		# "Emp_Com" is "comunero empadronado": registered member of the community
		community_member = r$Emp_Com == "si",
		labour_source = r$"Farm labor",
		has_offfarm_income = r$"off-farm income" == "Yes"
	)
	d$hired_labour <- grepl("Contratada", d$labour_source)
	d$labour_source <- gsub("Familia", "family", gsub("Contratada", "hired", gsub("Ayni [oó] minka", "exchange", d$labour_source)))
	d$labour_source <- gsub(" y |, ", ";", d$labour_source)

	# centroids of the shapefiles "CommunityBoundaries_Bolivia_*.shp"
	geo <- data.frame(
		location = c("Coromata Media", "Icrana", "Pairumani", "Pongonhuyo Wilajahuira"),
		latitude = c(-16.1501, -16.1157, -16.1183, -16.0982),
		longitude = c(-68.5390, -68.6013, -68.5731, -68.5806),
		geo_uncertainty = c(3800, 1800, 3200, 2000)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$geo_from_source <- TRUE
	d$geo_source <- "centroid of the community boundary"

	d$crop <- "potato"
	# one survey of the households in four communities
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield <- NA_real_
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- NA_real_

	animals <- c(Horses="horse", Cows="cattle", Bulls="cattle", Sheep="sheep", Llamas="llama", Alpacas="alpaca",
		Pigs="pig", Cuyes="guinea pig", Rabbits="rabbit", Chicken="chicken", Donkeys="donkey")
	dlong <- lapply(names(animals), function(i) data.frame(hhid=r$Code, animal=animals[[i]], heads=r[[i]]))
	dlong <- do.call(rbind, dlong)
	# cows and bulls are combined
	dlong <- aggregate(heads ~ hhid + animal, data=dlong, FUN=sum)
	dlong <- dlong[dlong$heads > 0, ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
