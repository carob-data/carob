# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Planting date is the start of the "time period covered" in the Dataverse metadata; the end date there is 2021-02-25, which is before the start, so 2022-02-25 was used as harvest date.
# Plot tuber weights (TTWP, MTWP) cannot be expressed per ha because plant spacing and plot size are not given (four plants per plot).
# No fertilizer or irrigation information.
# Relative humidity falls to about 10% on 2022-02-27 and 28 (after harvest); kept as recorded.

## NOT PROCESSED
# 01_Fieldbook: NTP, NPE, NPH, NMTP, NNoMTP, MTWP, NoMTWP, NMTPL, ATMW, TNTP, TNTPL, TTWP, TTWPL (per plot or per plant, see ISSUES).
# 03_RRC_G2_serp and 06_Layout: plot layout files (row and column are in the fieldbook).
# 07_Data_dictionary: codebook.

carob_script <- function(path) {
	
	"
Dataset for: Preliminary trial for late blight assessment in HERLB population (First trial_Oxapampa)

'An open-field trial was conducted in Oxapampa, Peru, at an elevation of 1810 meters above sea level during the rainy season of 2022 to assess the Late Blight (LB) response in the HERLB population. This population originated from crosses between advanced clones, referred to as LBHT, and HER clones (4x hybrids obtained from pre-breeding). The evaluation encompassed 2996 genotypes, organized in a row-column statistical design with four plants per plot and no replication. The varieties included in the trial had a known response to late infection, with Kory, Amarilis, and Yungay representing high resistance, moderate resistance, and susceptibility to LB, respectively. At 40 days after planting (DAP), a meticulous recording of the percentage of leaf area affected by late blight infection per plot was undertaken throughout the season. Subsequently, the area under the disease progress curve (AUDPC) was calculated, offering a comprehensive measure of the impact of late blight infection.'
"

uri <- "doi:10.21223/N00MNU"
group <- "varieties_potato"
ff <- carobiner::get_data(uri, path, group)

meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
																data_organization = "CIP",
																publication = NA,
																project = NA,
																design = "row-column",
																data_type = "experiment",
																treatment_vars = "variety",
																response_vars = "AUDPC;rAUDPC;disease_severity",
																notes = NA,
																carob_contributor = "Maryam Yahya",
																carob_date = "2026-12-09",
																carob_LLM = "Gemini 4 Neon; Claude Opus 5.5",
																carob_completion = 90,
																carob_effort = 2
)

f <- ff[basename(ff) == "01_Fieldbook_HERLB_PER_2022_LateBlight_Oxa.xlsx"]
r <- carobiner::read.excel(f, na=c("", "NA", "NULL"))
f1 <- ff[basename(ff) == "02_Material_List_HERLB_PER_2022_LateBlight_Oxa.xlsx"]
r1 <- carobiner::read.excel(f1)
f2 <- ff[basename(ff) == "05_Soil_Data-HERLB_PER_2022_LateBlight_Oxa.xlsx"]
r2 <- carobiner::read.excel(f2)
sval <- function(nm) {
	hit <- r2$Data[trimws(as.character(r2$Abbreviture)) == nm]
	if (length(hit) == 0) return(NA_character_)
	trimws(as.character(hit[1]))
}

id <- seq_len(nrow(r))
d <- data.frame(
	record_id = id,
	plot_id = as.character(r$plot),
	plot_row = as.integer(r$row),
	plot_columns = as.integer(r$column),
	variety = trimws(as.character(r$cip_number)),
	AUDPC = as.numeric(r$AUDPC) / 100,
	rAUDPC = as.numeric(r$rAUDPC)
)

ctrl <- tolower(trimws(as.character(r1$Is_control)))
alias <- data.frame(
	variety = trimws(as.character(r1$CIPNumber)),
	female_parent = trimws(as.character(r1$Female_AcceNumb)),
	male_parent = trimws(as.character(r1$Male_AcceNumb)),
	variety_population = trimws(as.character(r1$Population)),
	variety_type = ifelse(ctrl == "yes", trimws(as.character(r1$Family_AcceNumb)), NA_character_)
)
alias <- alias[!duplicated(alias$variety), ]
d <- merge(d, alias, by="variety", all.x=TRUE)

checks <- c(CIP377744.1="Kory", CIP384866.5="Amarilis", CIP720201="Yungay")
d$variety_code <- d$variety
d$variety <- ifelse(d$variety %in% names(checks), checks[d$variety], d$variety)
d$treatment <- d$variety
d$crop <- "potato"
d$country <- "Peru"
d$adm1 <- "Pasco"
d$adm2 <- "Oxapampa"
d$adm3 <- "Chontabamba"
d$location <- "Oxapampa"
d$planting_date <- "2021-10-22"
d$harvest_date <- "2022-02-25"
d$elevation <- 1810
d$latitude <- as.numeric(sval("Latitude"))
d$longitude <- as.numeric(sval("Longitude"))
d$geo_from_source <- TRUE
d$trial_id <- "HERLB_Oxapampa_2022"
d$on_farm <- FALSE
d$irrigated <- NA
d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
d$yield_part <- "tubers"
d$yield <- NA
d$yield_moisture <- NA
d$yield_isfresh <- NA
d$is_survey <- FALSE
d$stress <- "disease"
d$pathogen <- "Phytophthora infestans"
d$soil_sand <- as.numeric(sval("Sand"))
d$soil_silt <- as.numeric(sval("Silt"))
d$soil_clay <- as.numeric(sval("Clay"))
d$soil_texture <- "loam"
d$soil_BS <- as.numeric(sval("Base saturation"))
d$soil_CaCO3 <- as.numeric(sval("CaCO3")) * 10
d$soil_EC <- as.numeric(sval("Soil Electrical conductivity"))
d$soil_pH <- as.numeric(sval("Soil PH"))
d$soil_P <- as.numeric(sval("Phosphorus"))
d$soil_SOM <- as.numeric(sval("Organic matter"))
d$soil_K <- as.numeric(sval("Potassium"))
d$soil_Ca_exch <- as.numeric(sval("Exchangeable Calcium"))
d$soil_Mg_exch <- as.numeric(sval("Exchangeable Magnesium"))
d$soil_Na_exch <- as.numeric(sval("Exchangeable Sodium"))
d$soil_K_exch <- as.numeric(sval("Exchangeable Potassium"))
d$soil_ex_acidity <- as.numeric(sval("Aluminium + hidrogenum"))

pieces <- lapply(1:8, function(i) {
	data.frame(
		record_id = id,
		order = i,
		disease_severity = as.character(r[[paste0("LB", i)]])
	)
})
dlong <- do.call(rbind, pieces)
dlong <- dlong[!is.na(dlong$disease_severity) & nzchar(dlong$disease_severity), ]
dlong$disease <- "potato late blight"
dlong$severity_scale <- "0-100"

# hourly records (24 per day) from 2021-10-01; some Date cells are damaged, so the date comes from the row number
f3 <- ff[basename(ff) == "04_Weather_data-HERLB_PER_2022_LateBlight_Oxa.xlsx"]
w <- carobiner::read.excel(f3)
w$date <- as.Date("2021-10-01") + (seq_len(nrow(w)) - 1) %/% 24
wth <- data.frame(
	country = "Peru",
	location = "Oxapampa",
	latitude = d$latitude[1],
	longitude = d$longitude[1],
	date = as.character(sort(unique(w$date))),
	temp = as.vector(tapply(as.numeric(w$TEMP), w$date, mean)),
	tmin = as.vector(tapply(as.numeric(w$TEMP), w$date, min)),
	tmax = as.vector(tapply(as.numeric(w$TEMP), w$date, max)),
	rhum = as.vector(tapply(as.numeric(w$RH), w$date, mean))
)

carobiner::write_files(path, meta, d, long=dlong, wth=wth)
}