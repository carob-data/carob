# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Untangling crop management and environmental influences on wheat yield variability in Bangladesh: An application of non-parametric approaches

In South Asia, wheat is typically grown in favorable environments, although policies promoting intensification in Bangladesh's stress-prone coastal zone have resulted in expanded cultivation in this non-traditional area. Yield, crop management, and environmental observations were collected from 422 wheat fields in the 2012-13 season across six production environments in southern Bangladesh. Nutrient rates and genotypes were imposed. Management of other production factors varied from farmer to farmer.
"

notes <- "
	Farmer fields in southern Bangladesh (2012-13); N rate and variety were imposed, other management varied by farmer.
	Grain yield (t/ha -> kg/ha), plant density (per m2 -> per ha), and soil total N (% -> mg/kg) converted to Carob units.
	Sowing dates are MM/DD/YY (verified against DAYS from 2012-12-15); harvest_date is estimated as planting_date + maturity_days.
	In-season salinity (dS/m2 -> soil_EC in mS/cm), soil moisture storage (mm -> soil_SWC), and groundwater depth (cm -> m) stored in long by growth_stage and order.
	District spellings fixed (PUTALIKHALI -> Patuakhali, SHATKIRA -> Satkhira); UJIRPUR -> Uzirpur; SADAR prefixed with district name.
	Excel auto-fill numbers stripped from LT to map land_type; mixed soil texture and drainage classes retained with '; '.
	get_data warns that restricted R analysis files are skipped.
	Missing: P_fertilizer, K_fertilizer, yield_moisture.
	NOT PROCESSED
	Final_DATA_year_02.csv: GDD, categorical class/code columns, soil consistency/permeability, computed CN_Ratio.
	MetaData.csv: data dictionary only; restricted R analysis scripts not downloadable.
"

	uri <- "hdl:11529/11037"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT",
		publication = "doi:10.1016/j.agsy.2015.05.007",
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;variety",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-12-07",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 1
	)

	f <- ff[basename(ff) == "Final_DATA_year_02.csv"]
	r <- read.csv(f, check.names=FALSE)
	names(r) <- trimws(names(r))

	dist <- c(PUTALIKHALI="Patuakhali", BARISAL="Barisal", KHULNA="Khulna", SHATKIRA="Satkhira")
	div <- c(Patuakhali="Barisal", Barisal="Barisal", Khulna="Khulna", Satkhira="Khulna")
	adm2 <- unname(dist[as.character(r$DIST)])

	tex <- tolower(trimws(as.character(r$ST)))
	tex <- carobiner::replace_values(tex,
		c("mostly clay", "mostly silty clay loam", "mostly silt loam", "predominatly silty caly",
		  "mixed clay and silty caly", "mixed silt clay loam & silt loam"),
		c("clay", "silty clay loam", "silty loam", "silty clay",
		  "clay; silty clay", "silty clay loam; silty loam")
	)

	# Strip Excel auto-fill trailing numbers from "Medium High Land 2..145"
	ltype <- tolower(trimws(gsub(" [0-9]+$", "", as.character(r$LT))))
	ltype <- carobiner::replace_values(ltype, c("high land", "medium high land"), c("high", "medium high"))

	drain <- tolower(trimws(as.character(r$DC)))
	drain <- carobiner::replace_values(drain,
		c("poorly drain early", "mostly poorly drain early", "mixed poorly dranined early and late",
		  "mostly imperfectly drainage", "mixed poorly dranined early and mod well drain"),
		c("poorly drained", "poorly drained", "poorly drained",
		  "somewhat poorly drained", "poorly drained; moderately well drained")
	)

	adm3 <- carobiner::fix_name(as.character(r$UPZ), "title")
	adm3[adm3 == "Ujirpur"] <- "Uzirpur"
	sadar <- !is.na(adm3) & adm3 == "Sadar"
	adm3[sadar] <- paste(adm2[sadar], "Sadar")
	location <- carobiner::fix_name(as.character(r$VILL), "title")
	location <- gsub("(sanka)", "(Sanka)", location, fixed=TRUE)

	pdate <- as.Date(r$DATE_SOW, format="%m/%d/%y")

	d <- data.frame(
		country = "Bangladesh",
		adm1 = unname(div[adm2]),
		adm2 = adm2,
		adm3 = adm3,
		location = location,
		latitude = as.numeric(r$LAT),
		longitude = as.numeric(r$LONG),
		geo_from_source = TRUE,
		season = gsub("rabi 12-13", "rabi", tolower(r$SEASON)),
		trial_id = paste(r$FARMER, "rabi_2012"),
		plot_id = as.character(seq_len(nrow(r))),
		crop = "wheat",
		variety = trimws(as.character(r$GEN)),
		variety_code = trimws(as.character(r$GEN_ID)),
		treatment = paste(trimws(as.character(r$GEN)), r$N_RATE),
		N_fertilizer = as.numeric(r$N_RATE),
		planting_date = as.character(pdate),
		# estimated from planting_date + maturity_days
		harvest_date = as.character(pdate + as.integer(r$Maturity_days)),
		yield = as.numeric(r$GY) * 1000,
		yield_part = "grain",
		yield_isfresh = NA,
		plant_density = as.numeric(r$PLANT_POP) * 10000,
		maturity_days = as.numeric(r$Maturity_days),
		irrigation_number = as.integer(r$Irrigation),
		weeding_done = r$Weeding > 0,
		weeding_times = as.integer(r$Weeding),
		rain = as.numeric(r$RAINFALL),
		land_type = ltype,
		soil_drainage = drain,
		soil_pH = as.numeric(r$pH),
		soil_SOC = as.numeric(r$SOC),
		soil_N_total = as.numeric(r$TN) * 10000,
		soil_texture = tex,
		on_farm = TRUE,
		is_survey = FALSE,
		irrigated = TRUE
	)
	d$record_id <- as.integer(seq_len(nrow(d)))

	stages <- list(
		planting = list(ord=1L, sal="SAL_PLANT", moist=NULL, gw="GW_PLANT"),
		"crown root" = list(ord=2L, sal="SAL_CRI", moist="MOIST_CRI", gw=NULL),
		flowering = list(ord=3L, sal="SAL_FLR", moist="MOIST_FLR", gw="GW_FLR"),
		"grain filling" = list(ord=4L, sal="SAL_GRFILL", moist="MOIST_GRFILL", gw="GW_GRFILL")
	)
	long <- do.call(rbind, lapply(names(stages), function(st) {
		sp <- stages[[st]]
		data.frame(
			record_id = d$record_id,
			order = sp$ord,
			growth_stage = st,
			soil_EC = if (!is.null(sp$sal)) as.numeric(r[[sp$sal]]) else NA_real_,
			soil_SWC = if (!is.null(sp$moist)) as.numeric(r[[sp$moist]]) else NA_real_,
			groundwater_depth = if (!is.null(sp$gw)) as.numeric(r[[sp$gw]]) / 100 else NA_real_
		)
	}))
	long <- long[!(is.na(long$soil_EC) & is.na(long$soil_SWC) & is.na(long$groundwater_depth)), ]
	rownames(long) <- NULL

	carobiner::write_files(path, meta, d, long=long, notes=notes)
}
