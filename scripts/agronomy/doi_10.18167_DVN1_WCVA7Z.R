# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weeding_regime: critical-period weeding regime from the readme (T1-T8)

carob_script <- function(path) {

"
Dataset on weed sampling, biomass and rice yield to determine critical period of weed interference in rainfed low-input cropping systems in the middle-west region of Madagascar

Full dataset (raw data calculated at plot level) on weed biomass, Weed cover, weed surveys and rice yield, tiller number and height based on a experiment to determine the critical period of weed interference in the middle-west region of Madagascar on two cropping seasons (2016/17 and 2017/18).
"

issues <- "
	DataCPWI20162018_Climate.csv file is restricted (not open).
"

notes <- "
	Wide table d holds the 96 unique plot-level harvest records from DataCPWI20162018_WeedBiomass&Riceharvest.csv; repeated in-season measurements (mean plant_height at 60 DAS from DataCPWI_201718_RiceTillers&Height.csv and weed_cover across dates/DAS from DataCPWI201618_WeedSurvey.csv) are placed in long linked by record_id.
	Weed biomass in the source is in g/m2 (readme) and converted to kg/ha (* 10).
	NT plots used a living mulch of Stylosanthes guianensis (per readme); irrigated = FALSE (rainfed per abstract); design = RCBD (4 blocks).
	Not reported in source: N_fertilizer, P_fertilizer, K_fertilizer; 2017 NT was not conducted (only CT in 2017, CT and NT in 2018).
	Not processed: DataCPWI20162018_SPADMeasurements.csv, DataCPWI20162018_WeedTypeBiomass.csv, DataCPWI20162018_YieldLoss.csv (derived), and species-level weed cover columns in WeedSurvey.csv.
"

	uri <- "doi:10.18167/DVN1/WCVA7Z"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization="SSSA; CIRAD; FOFIFA",
		publication=NA,
		project=NA,
		carob_effort=NA,
		carob_date="2025-12-04",
		design="RCBD",
		data_type="experiment",
		treatment_vars="land_prep_method;weeding_regime",
		response_vars="yield;dmy_residue;weed_biomass",
		carob_contributor="Cedric Ngakou",
		carob_completion=75
	)

	f1 <- ff[basename(ff) == "DataCPWI_201718_RiceTillers&Height.csv"]
	f2 <- ff[basename(ff) == "DataCPWI20162018_WeedBiomass&Riceharvest.csv"]
	f3 <- ff[basename(ff) == "DataCPWI201618_WeedSurvey.csv"]

	r1 <- read.csv(f1, sep=";", na.strings=c("na", "NA", ""))
	r2 <- read.csv(f2, sep=";", na.strings=c("na", "NA", ""))
	r3 <- read.csv(f3, sep=";", na.strings=c("na", "NA", ""))

	# Plot-level harvest table (wide)
	wr <- c(
		"T1"="weed free",
		"T2"="weed free 0-60 DAS",
		"T3"="weed free 0-40 DAS",
		"T4"="weed free 0-20 DAS",
		"T5"="weedy",
		"T6"="weedy 0-60 DAS",
		"T7"="weedy 0-40 DAS",
		"T8"="weedy 0-20 DAS"
	)

	d <- data.frame(
		record_id=seq_len(nrow(r2)),
		trial_id=paste("Ivory", r2$Year, sep="_"),
		plot_id=paste(r2$SoilMgt, r2$Year, r2$Block, r2$Weeding_regimes, sep="_"),
		country="Madagascar",
		adm1="Vakinankaratra",
		location="Ivory",
		longitude=46.4164,
		latitude=-19.548,
		geo_from_source=FALSE,
		on_farm=FALSE,
		is_survey=FALSE,
		irrigated=FALSE,
		crop="rice",
		rep=as.integer(r2$Block),
		treatment=paste(r2$SoilMgt, r2$Weeding_regimes, sep="_"),
		land_prep_method=ifelse(r2$SoilMgt == "CT", "conventional", "none"),
		weeding_regime=unname(wr[as.character(r2$Weeding_regimes)]),
		planting_date=ifelse(r2$SoilMgt == "CT" & r2$Year == 2017, "2016-11-22",
			ifelse(r2$SoilMgt == "CT" & r2$Year == 2018, "2017-11-28",
			ifelse(r2$SoilMgt == "NT" & r2$Year == 2018, "2017-11-27", NA_character_))),
		harvest_date=ifelse(r2$SoilMgt == "CT" & r2$Year == 2017, "2017-03-21",
			ifelse(r2$SoilMgt == "CT" & r2$Year == 2018, "2018-04-04",
			ifelse(r2$SoilMgt == "NT" & r2$Year == 2018, "2018-03-29", NA_character_))),
		plot_area=as.numeric(r2$HarvestedArea),
		yield=as.numeric(r2$Rice_yield) * 1000,
		yield_part="grain",
		yield_moisture=14,
		dmy_residue=as.numeric(r2$Straw_dryweight) * 1000,
		weed_biomass=as.numeric(r2$TotalWeedBiomass) * 10 # g/m2 -> kg/ha
	)

	# Repeated in-season observations (long): mean plant height at 60 DAS (r1) and weed cover (r3)
	r1_agg <- stats::aggregate(height_cm ~ SoilMgt + Year + Block + Weeding_regimes + DAS,
		data=r1, FUN=mean, na.rm=TRUE)
	d1long <- data.frame(
		plot_id=paste(r1_agg$SoilMgt, r1_agg$Year, r1_agg$Block, r1_agg$Weeding_regimes, sep="_"),
		DAP=as.integer(r1_agg$DAS),
		plant_height=r1_agg$height_cm
	)
	d1long <- merge(d[, c("record_id", "plot_id")], d1long, by="plot_id")
	d1long$plot_id <- NULL

	d3long <- data.frame(
		plot_id=paste(r3$SoilMgt, r3$Year, r3$Block, r3$Weeding_regimes, sep="_"),
		date=as.character(as.Date(r3$Date, "%d/%m/%Y")),
		DAP=as.integer(sub(" DAS", "", r3$DAS)),
		weed_cover=as.numeric(r3$WeedCover)
	)
	d3long <- merge(d[, c("record_id", "plot_id")], d3long, by="plot_id")
	d3long$plot_id <- NULL

	dlong <- merge(d1long, d3long, by=c("record_id", "DAP"), all=TRUE)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}



