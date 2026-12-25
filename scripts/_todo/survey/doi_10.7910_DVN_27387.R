# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# awd_score: alternate wetting and drying (AWD) score of the field (0 to 1), estimated by the researchers
# irrigation_land_prep, irrigation_transplanting, irrigation_growth: depth of irrigation water applied by stage (mm)
# irrigation_hours: total duration of all irrigation events (hours)
# land_prep_labour, planting_labour, irrigation_labour, biocide_labour, OM_labour, harvest_labour, postharvest_labour: labour by operation; family, hired and exchange (person-days/ha)
# residue_price: price of rice straw (currency/kg)

## NEW VALUES
# transplanting_method: throwing (seedling broadcasting)
# fertilizer_type: ammonium bicarbonate

carob_script <- function(path) {

"
Role of Institution and Policies for adoption of water saving technology in China

The farm survey data was used to explore the roles of pricing policy, institutions and infrastructures for rice farmers water saving behavior using the water users group, farmers input output and water use/management data in Zhanghe Irrigation System Hubei China.
"

issues <- "
	The codes for crop establishment are not documented; 1 is taken as transplanting and 2 as throwing of seedlings.
	The type of manure is coded without explanation.
	A mu differs between farmers in the source (650 to 1400 m2); areas were converted with the value for the field.
	The insecticides include fungicides (e.g. Jinggangmeisu, that is validamycin); they were not separated.
	The AWD score is not explained and is missing for 15 farms.
	Farm W013 used 100 t/ha of manure and T100 irrigated 1225 mm; kept as reported.
"

notes <- "
	Survey of 137 farms in the Zhanghe Irrigation System for the rice crop of 2008; one field per farm.
	The household-level file has yield, irrigation and harvest data for all farms, and input data for 116.
	Variety, seedling age, planting and harvest dates, head of household, pesticide applications and straw are from the other files.
	Fields with several varieties have one record, with all variety names; the seedling age is then the average.
	planting_date is the transplanting date minus the age of the seedlings.
	P and K were computed from the P2O5 and K2O content of products; they were converted to elements.
	Irrigation depth is in mm; the file with irrigation events shows that 'cm' in the codebook is not correct.
	Labour is in person-days/ha; labour is the sum of all operations, including the seedbed, hauling and drying.
	Costs and variable_cost only include what was paid, not the imputed cost of family labour and own machines.
	planting_cost and planting_labour include the seedbed; harvest_cost includes threshing.
	herbicide_amount and insecticide_amount are kg of active ingredient, without those used in the seedbed.
	Coordinates are for the towns of Tuanlin, Lengshui, Pailou and Wulipu (Wuli).
	The other survey in this area (1999 and 2000; doi:10.7910/DVN/26299) has other households.
	NOT PROCESSED: dates, products and labour of single fertilizer, pesticide and irrigation applications; water pricing.
	NOT PROCESSED: water user groups, other parcels of the farm, wells, pumps, ponds, assets and seedbed inputs.
"

	uri <- "doi:10.7910/DVN/27387"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "China 2008 I-O and HH Data (HH Level).xls"]
	f2 <- ff[basename(ff) == "CROPESTAB_WA_08.xls"]
	f3 <- ff[basename(ff) == "FERTILIZER_WA_08.xls"]
	f4 <- ff[basename(ff) == "HARVEST_WA_O8.xls"]
	f5 <- ff[basename(ff) == "FO1_DEMOG_08.xls"]
	f6 <- ff[basename(ff) == "MANHANDWEED_WA_08.xls"]
	f7 <- ff[basename(ff) == "LANDPREP_WA_08.xls"]
	f8 <- ff[basename(ff) == "INSECTICIDE_WA_08.xls"]
	f9 <- ff[basename(ff) == "HERBICIDE_WA_08.xls"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2, sheet="CESeeds", skip=4)
	r3 <- carobiner::read.excel(f3, sheet="CHEMFERT", skip=3)
	r4 <- carobiner::read.excel(f4, sheet="PRODUCTION", skip=3)
	r5 <- carobiner::read.excel(f5, sheet="Demog", skip=5)
	r6 <- carobiner::read.excel(f6, sheet="Manure", skip=3)
	r7 <- carobiner::read.excel(f7, sheet="LPrep", skip=2)
	r8 <- carobiner::read.excel(f8, skip=3)
	r9 <- carobiner::read.excel(f9, skip=3)

	mu <- r1$sqmmu / 10000

	d <- data.frame(
		hhid = r1$farmid,
		country = "China",
		adm1 = "Hubei",
		adm2 = r1$county,
		adm3 = r1$town,
		location = r1$village,
		survey_year = 2008L,
		season = "summer",
		crop = "rice",
		field_size = r1$areapltdha,
		land_form = c("flat", "slightly rolling", "rolling")[r1$rktopo],
		soil_texture = c(NA, "clay", "clay loam", "sandy loam")[r1$rksoiltype],
		seed_rate = r1$qtyseedha,
		seed_price = r1$price,
		seed_cost = r1$seedcostha,
		fertilizer_used = r1$cfqtykgha > 0,
		fertilizer_amount = r1$cfqtykgha,
		fertilizer_cost = r1$cfcostha,
		N_fertilizer = r1$kgnha,
		P_fertilizer = r1$kgpha / 2.29,
		K_fertilizer = r1$kgkha / 1.2051,
		herbicide_used = r1$heqtykgha > 0,
		herbicide_amount = r1$hekgaiha,
		herbicide_cost = r1$hecostha,
		insecticide_used = r1$insqtykgha > 0,
		insecticide_amount = r1$inskgaiha,
		insecticide_cost = r1$inscostha,
		irrigated = (r1$irfreqlp + r1$irfreqtp + r1$irfreqcg) > 0,
		irrigation_scheme = "Zhanghe",
		irrigation_number = as.integer(r1$irfreqlp + r1$irfreqtp + r1$irfreqcg),
		irrigation_amount = r1$netdepthlp + r1$netdepthtp + r1$netdepthcg,
		irrigation_land_prep = r1$netdepthlp,
		irrigation_transplanting = r1$netdepthtp,
		irrigation_growth = r1$netdepthcg,
		irrigation_hours = r1$durationlp + r1$durationtp + r1$durationcg,
		irrigation_cost = r1$irrcostha,
		awd_score = r1$awd,
		harvest_method = c("combine harvester", NA, "manual")[r1$hpower - 2],
		yield = r1$yield,
		crop_price = r1$pyuankg,
		crop_value = r1$total_returns,
		currency = "CNY",
		variable_cost = r1$total_paidoutcosts,
		land_prep_cost = r1$lptotfuecst + r1$lpmachrntlha + r1$lphirlbcstha + r1$lpothcstha,
		planting_cost = r1$sbtotfuecstha + r1$sbhirlbcstha + r1$sbmacrntlha + r1$sbothcstha + r1$cerntcstha + r1$cefuecstha + r1$cehirlbcstha + r1$ceothcstha,
		harvest_cost = r1$totfuecst + r1$hmachrntlha + r1$hhirlbcst + r1$hothcstha + r1$thfuecstha,
		OM_cost = r1$macostha,
		land_prep_labour = r1$lpmdfamha + r1$lpmdhirha,
		planting_labour = r1$sbmdfamha + r1$sbmdhirha + r1$cemdfamha + r1$cemdexcha + r1$cemdhirha,
		fertilizer_labour = r1$cfmdfamha,
		weeding_labour = r1$hwmdfamha,
		biocide_labour = r1$hemdfamha + r1$inmdfamha + r1$inmdexcha,
		OM_labour = r1$mamdfamha,
		irrigation_labour = r1$irmdfamha + r1$irmdexcha,
		harvest_labour = r1$hmdfamha + r1$hmdexcha + r1$hmdhirha + r1$thmdfamha,
		postharvest_labour = r1$haumdfamha + r1$haumdexcha + r1$haumdhirha + r1$drmdfamha + r1$drmdexcha,
		hh_size = as.integer(r1$nohh),
		education_years = r1$schhh,
		farmland = r1$parea * mu
	)
	d$labour <- rowSums(d[grep("_labour$", names(d))])
	d$fertilizer_price <- ifelse(d$fertilizer_amount > 0, d$fertilizer_cost / d$fertilizer_amount, NA)
	i <- d$irrigation_number > 0
	d$irrigation_duration <- ifelse(i, d$irrigation_hours / d$irrigation_number, NA)

	## crop establishment
	r2 <- r2[!is.na(r2$FARMID), ]
	v <- gsub("you", "You", trimws(r2$VARIETY))
	v <- gsub("^([A-Z][a-z]+)You", "\\1you", v)
	# "hao" is "number"
	v <- gsub("([0-9I])hao$", "\\1", v)
	v <- gsub("#$", "", v)
	r2$variety <- v
	variety <- aggregate(r2["variety"], list(hhid=r2$FARMID), function(x) paste(unique(x), collapse=";"))
	age <- aggregate(list(transplanting_days=as.numeric(r2$SEEDAGE)), list(hhid=r2$FARMID), function(x) round(mean(x, na.rm=TRUE)))
	est <- aggregate(list(transplanting_date=as.Date(r2$CEDATE), method=r2$METHOD1), list(hhid=r2$FARMID), min)
	d <- merge(d, variety, by="hhid", all.x=TRUE)
	d <- merge(d, age, by="hhid", all.x=TRUE)
	d <- merge(d, est, by="hhid", all.x=TRUE)
	d$transplanting_days[is.nan(d$transplanting_days)] <- NA
	d$planting_date <- as.character(d$transplanting_date - d$transplanting_days)
	d$transplanting_date <- as.character(d$transplanting_date)
	d$planting_method <- ifelse(is.na(d$method), NA, "transplanting")
	d$transplanting_method <- c("manual", "throwing")[d$method]
	d$method <- NULL

	## fertilizer products on the field with input data
	r3 <- r3[!is.na(r3$BRAND) & r3$PARTYPE %in% c(1, 3), ]
	b <- tolower(r3$BRAND)
	r3$fertilizer_type <- "NPK"
	r3$fertilizer_type[grepl("urea", b)] <- "urea"
	r3$fertilizer_type[b %in% c("n", "ammonium bicarbonate")] <- "ammonium bicarbonate"
	r3$fertilizer_type[b == "p"] <- "SSP"
	r3$fertilizer_type[b %in% c("k", "kcl")] <- "KCl"
	r3$fertilizer_type[b == "zn"] <- "unknown"
	ft <- aggregate(r3["fertilizer_type"], list(hhid=r3$FARMID), function(x) paste(sort(unique(x)), collapse=";"))
	d <- merge(d, ft, by="hhid", all.x=TRUE)
	d$fertilizer_type[d$fertilizer_used %in% FALSE] <- "none"

	## manure; the amount was not always given
	om <- data.frame(hhid = r6$FARMID[!is.na(r6$TYPE)], OM_used = TRUE)
	d <- merge(d, om, by="hhid", all.x=TRUE)
	d$OM_used[is.na(d$OM_used) & !is.na(d$labour)] <- FALSE
	d$OM_type <- ifelse(d$OM_used, "unknown", "none")
	d <- merge(d, data.frame(hhid=r1$farmid, OM_amount=r1$maqtykgha), by="hhid")
	d$OM_amount[d$OM_used & (d$OM_amount == 0)] <- NA

	## power for ploughing: 1 is tractor, 2 is animal
	r7 <- r7[(r7$code == 3) & grepl("1|2", r7$PLSOURCE), ]
	s <- gsub(",", ";", gsub("2", "animal", gsub("1", "tractor", r7$PLSOURCE)))
	pw <- aggregate(list(land_prep_traction=s), list(hhid=r7$FARMID), function(x) {
		paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";")
	})
	d <- merge(d, pw, by="hhid", all.x=TRUE)

	## number of pesticide applications
	n <- aggregate(list(insecticide_times=as.integer(r8$SEQUENCE)), list(hhid=r8$FARMID), max)
	d <- merge(d, n, by="hhid", all.x=TRUE)
	d$insecticide_times[d$insecticide_used %in% FALSE] <- 0L
	n <- aggregate(list(herbicide_times=as.integer(r9$SEQUENCE)), list(hhid=r9$FARMID), max)
	d <- merge(d, n, by="hhid", all.x=TRUE)
	d$herbicide_times[d$herbicide_used %in% FALSE] <- 0L

	## harvest and straw
	h <- data.frame(
		hhid = r4$FARMID,
		harvest_date = as.character(as.Date(r4$HDATE)),
		fwy_residue = r4$STRWKG / r4$AREAPLTDHA,
		residue_price = r4$YUANSTRW
	)
	d <- merge(d, h[!is.na(h$hhid), ], by="hhid", all.x=TRUE)

	## head of household
	r5 <- r5[(r5$RELHH == 1) %in% TRUE, ]
	p <- data.frame(
		hhid = r5$FARMID,
		is_head = TRUE,
		sex = c("male", "female")[r5$SEX],
		age = as.numeric(r5$AGE)
	)
	d <- merge(d, p, by="hhid", all.x=TRUE)

	geo <- data.frame(
		adm3 = c("Tuanlin", "Lengshui", "Pailou", "Wuli"),
		longitude = c(112.1761, 112.4348, 112.2821, 112.2008),
		latitude = c(30.8769, 31.1122, 31.0545, 30.7370),
		geo_uncertainty = 10000,
		geo_source = "GeoNames"
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_from_source <- FALSE

	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
