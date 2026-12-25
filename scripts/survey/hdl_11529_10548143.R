# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# hdl:11529/10548307 (TAMASA Tanzania compilation) has the same crop cuts

carob_script <- function(path) {

"Replicated crop-cuts and related agronomy data for maize from 142 farmers' fields in Southern, Eastern and Northern Zones in 2014/2015 season. The soils data from these fields can be found here. (2017-12-17)"

issues <- "
	Grain sample heavier than the dry cobs in 4 quadrats; yield and shelling percentage set to NA. The original yields are:
	IR020701 q1 4055.7, SN020901 q3 2985.8, NJ020801 q1 2290.5, RV010101 q1 1334.8 kg/ha (shelling 130, 127, 110, 103%).
	MB010101: the grain weights of quadrats 2 (0.157 kg) and 3 (0.284 kg) seem swapped (shelling 46 and 146%).
	They were swapped back (82 and 81%); yields changed from 548.0 to 991.3 (q2) and from 1661.4 to 918.5 kg/ha (q3).
	Tanga: shelling ratios of 0.22-0.39 in several quadrats give yields that are probably too low; kept.
	RV020301 quadrat 2 has a yield just above the fresh weight of the cobs; kept.
	Farm RK010801 has 5 quadrats and SN010101 has quadrat 3 twice, with different data; perhaps two farms. Kept as they are.
"

notes <- "
	One record per quadrat (25 m2, rep), 2 to 5 quadrats per farm. The farm is hhid and trial_id.
	Farm code RV011001 is used for a farm in Namtumbo and for one in Mbeya Rural. The second is MB020401 in the soil data (same
	coordinates). Farm IR030802 in Mninga is IR030901 in the soil data. The codes of the soil data are used for both.
	A010401 q3 and K020201 q1: dry cobs are less than 1 g heavier than fresh cobs (moisture -0.06 and -0.006%); yields kept.
	Zone is not an administrative unit; it is now in region. Village and Ward were swapped.
	Yield is grain dry weight * 1.125, about 12.5% moisture. fwy_cobs, plant and cob density were computed from the quadrat.
	Mahenge-Gounguza: latitude was changed by an Excel fill-down (-5.085, -4.085, -3.085); the first is used for all.
	Sampling dates 9 May to 9 October 2015 have day and month swapped; all others are 28 August to 25 September.
	hhid is the key to merge with the soil data in hdl:11529/2188664: 115 of the 137 farms have soil data, all within 150 m.
	The same soil data are in hdl:11529/10548219, but without farm codes.
	MISSING: planting date (it was guessed as 2014), variety, fertilizer, irrigation.
"

	uri <- "hdl:11529/10548143"
	group <- "survey"
	ff	<- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		related_to = "soil:hdl_11529_2188664",
		project = "TAMASA",
		data_type = "crop-cuts",
		design = NA,
		response_vars = "yield",
		treatment_vars = "none",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2024-06-04",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)
	
	f <- ff[basename(ff) == "TAMASA_TZ_CC_Yield_2015.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Data", n_max=425)

	d <- data.frame(
		country = r$Country,
		region = r$Zone,
		adm1 = r$Region,
		adm2 = r$District,
		adm3 = r$Ward,
		location = r$Village,
		latitude = r$Latitude,
		longitude = r$Longitude,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		hhid = r$Farm_ID,
		rep = as.integer(r$Quadrant),
		sample_id = r$SSID,
		is_survey = TRUE,
		on_farm = TRUE,
		crop_cut = TRUE,
		plot_area = 25,
		crop = "maize",
		# from 25 m2 to 1 ha
		plant_density = r$`Plant Stands` * 400,
		cob_density = r$`Number of Cobs` * 400,
		fwy_cobs = r$`Total Cob fresh wt` * 400,
		shelling_percentage = r$`Sheliing Factor` * 100,
		yield_part = "grain",
		yield = r$`Grain yield (kg/ha@12.5%)`,
		yield_isfresh = TRUE,
		yield_moisture = 12.5
	)

	d$hhid[d$hhid == "RV011001" & d$adm2 == "Mbeya Rural"] <- "MB020401"
	d$hhid[d$hhid == "IR030802"] <- "IR030901"
	d$trial_id <- d$hhid
	
	# MB010101: grain weights of quadrats 2 and 3 are swapped
	q2 <- which(r$Farm_ID == "MB010101" & r$Quadrant == 2)
	q3 <- which(r$Farm_ID == "MB010101" & r$Quadrant == 3)
	grain <- r$`Grain Wt SS (kg)`
	d$yield[q2] <- d$yield[q2] * grain[q3] / grain[q2]
	d$yield[q3] <- d$yield[q3] * grain[q2] / grain[q3]
	d$shelling_percentage[q2] <- 100 * grain[q3] / r$`Dry Wt of Cobs SS (kg)`[q2]
	d$shelling_percentage[q3] <- 100 * grain[q2] / r$`Dry Wt of Cobs SS (kg)`[q3]

	# grain that is heavier than the cobs
	bad <- which(d$shelling_percentage > 100)
	d$yield[bad] <- NA
	d$shelling_percentage[bad] <- NA

	# Mahenge - Gounguza: latitude incremented by Excel fill-down (-5.085, -4.085, -3.085)
	d$latitude[d$location == "Mahenge - Gounguza"] <- -5.085

	day <- as.Date(r$`sampling Date`)
	swap <- which(format(day, "%m") != "08" & format(day, "%d") == "09" | format(day) == "2015-08-09")
	day[swap] <- as.Date(format(day[swap], "%Y-%d-%m"))
	d$harvest_date <- ifelse(is.na(day), "2015", as.character(day))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
