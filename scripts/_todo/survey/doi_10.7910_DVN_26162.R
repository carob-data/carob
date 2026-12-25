# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_type: upland or midland
# sodic_area: percentage of the area of the parcel that is affected by sodicity

carob_script <- function(path) {

"
Development of Technologies to Harness the Productivity Potential of the Salt-affected areas of the Indo-Gangetic, Mekong, and Nile River Basins

The benchmark survey was used to develop a systematic understanding of target environments and the livelihood of people as bases for exploring opportunities for improving water productivity and farmer's livelihood.   A paper was made to model the technical efficiency of the farmers using human capital (education), other socio-economic factors, degree of salinity/sodicity, and technology use, in explaining inefficiency of rice production system in selected districts of India.
"

issues <- "
	The project description mentions 150 households in 2004-05 and 53 in Iran, but the files only have 50 households for 2004-05 and 50 for 2006-07.
	The households of 2006-07 (file 'Lucknow') have no name of a district or village. They are taken to be in Unnao, the only other district in the description that is near Lucknow.
	There is no code list for the 2006-07 survey. Rice and wheat were recognized by comparing seed rates, prices and yields between tables.
	The type of phosphate fertilizer is not given. It is taken to be DAP if the price was 8 rupees per kg or more, and otherwise SSP.
	The codebook has Siddharthnagar as the second district, but the data have Sultanpur.
	Coordinates of Unnao are approximate, for the district.
"

notes <- "
	Two surveys of farmers on sodic soils in Uttar Pradesh: 50 households in Faizabad and Sultanpur (2004-05) and 50 other households near Lucknow (2006-07).
	The two Excel files are about different households; one is not an update of the other.
	One record for each household, parcel, season and crop. Rented parcels are also in the table that was used, so that the separate table of rented land was not needed.
	Areas are in bigha: 0.1 ha in Faizabad and Sultanpur, and 0.27 ha in the 2006-07 survey, as given in the files.
	Sugarcane and pigeon pea grow in both seasons and were entered twice, once without a harvest. They have one record. The season of sugarcane is not given.
	Where maize was grown with pigeon pea, the first harvest is maize and the second is pigeon pea.
	Mustard that was grown with wheat or pulses has its own record, with the main crop in intercrops. One mustard yield above 1000 kg/ha was set to NA.
	Code 10 can be either pea or chickpea (with mustard); crop has both names.
	Inputs and costs of 2004-05 were recorded for one parcel of each household. They are linked to that parcel; for household 17 this is parcel 5, by its area and harvest.
	The rabi inputs of household 20 are not used, as that parcel was fallow.
	Inputs of 2006-07 have no parcel number. They are linked to the parcel of the household with the same crop and the closest yield.
	A yield missing in the parcel table of 2006-07 is from the table of inputs, if it was linked.
	Urea of 200 kg per bigha or more, seed above 15 (rice) or 70 (wheat) and irrigation costs above 1000 rupees per bigha are totals or errors, and were set to NA.
	Labour is in person-days, for all activities on the parcel.
	Potassium was not asked for, so that K_fertilizer is missing.
	Fallow parcels, and other crops of 2006-07 of which the code is not known, were removed.
	NOT PROCESSED: labour, plough costs and pesticides in 2006-07; marketing, income, assets, animals and changes in the economy.
"

	uri <- "doi:10.7910/DVN/26162"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "CPWF",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "CPWF Final Baseline Survey - DTA MGT.xls"]
	f2 <- ff[basename(ff) == "CPWF-Lucknow Dataset (Updated) - Jul. 28 DTA. MGT.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="OWNLAND", skip=2)
	r2 <- carobiner::read.excel(f1, sheet="HHHead_Info + HHInc")
	r3 <- carobiner::read.excel(f1, sheet="GENERAL", skip=2)
	r4 <- carobiner::read.excel(f1, sheet="COSTRTN", skip=4)
	r5 <- carobiner::read.excel(f1, sheet="Labor Days", skip=5)
	r6 <- carobiner::read.excel(f2, sheet="Basic Information (ok)", skip=1)
	r7 <- carobiner::read.excel(f2, sheet="HH Characteristics", skip=1)
	r8 <- carobiner::read.excel(f2, sheet="Land Ownership", skip=1)
	r9 <- carobiner::read.excel(f2, sheet="Cultivated Land", skip=2)
	r10 <- carobiner::read.excel(f2, sheet="Costs and Returns", skip=2)
	r1 <- r1[!is.na(r1$IDNO), ]
	r4 <- r4[!is.na(r4$IDNO), ]
	r5 <- r5[!is.na(r5$IDNO), ]

	## Faizabad and Sultanpur, 2004-05
	# 14 and 20 are other crops and fallow; 10 is pea or chickpea with mustard; 11 is wheat with mustard; 18 is maize with pigeon pea
	crops <- c("rice", "wheat", "sugarcane", "oilseed", "pigeon pea", "potato", "onion", "spices", "vegetable", "chickpea;pea", "wheat", "berseem clover", "maize",
		NA, "pea", "lentil", "forage crop", "maize", "black gram", NA, "linseed")
	ricevar <- c("Sarjoo-52", "Sambha Mahsuri", "Swarna Mahsuri", "hybrid", "PVS line", "Pant 10", "Mahsuri", "Usar Dhan-3", "Pant-12", "Basmati", "NDR-97", "NDR-359")
	# code 2 is a rice variety
	wheatvar <- c("M-234", NA, "HD2285", "Kundan", "LOK-1", "PBW-54", "Sonalika")
	r1[r1 == 0 & names(r1)[col(r1)] %in% c("STYPE", "LTYPE", "SOIRRI", "TSTATUS", "KCROP", "RCROP", "KVAR", "RBVAR", "KAREA", "RAREA")] <- NA
	parcel <- data.frame(
		id = r1$IDNO,
		number = r1$IOPN,
		# two parcel numbers were used twice
		field_id = paste0(r1$IOPN, c("", "b")[ave(r1$IOPN, r1$IDNO, r1$IOPN, FUN=seq_along)]),
		adm2 = c("Faizabad", "Sultanpur")[r1$DISTRICT],
		soil_texture = c("loam", "sandy loam", "clay", "clay loam", "sand", NA)[r1$STYPE],
		soil_constraint = c(NA, NA, NA, NA, NA, "saline alkaline")[r1$STYPE],
		land_type = c("upland", "midland")[r1$LTYPE],
		sodic_area = r1$PRCNTSDC,
		irrigated = r1$SOIRRI != 7,
		irrigation_source = c("unknown", "unknown", "groundwater", "groundwater", "groundwater", "canal", "none", "unknown")[r1$SOIRRI],
		irrigation_lifting = c("diesel pump", "diesel pump", "electric pump", "electric pump", "motorized pump", NA, NA, "diesel pump")[r1$SOIRRI],
		land_tenure = ifelse(r1$OWNARNT == 1, "own", c("rented", "sharecropped", NA, NA, "mortgaged", "sharecropped")[r1$TSTATUS])
	)
	kharif <- data.frame(parcel, season = "kharif", code = r1$KCROP, area = r1$KAREA * 0.1, output = r1$KOUTPUT * 100,
		variety = ifelse(r1$KCROP == 1, ricevar[r1$KVAR], NA))
	rabi <- data.frame(parcel, season = "rabi", code = r1$RCROP, area = r1$RAREA * 0.1, output = r1$ROUTPUT * 100,
		variety = ifelse(r1$RCROP %in% c(2, 11), wheatvar[r1$RBVAR], NA))
	kharif$crop <- crops[kharif$code]
	rabi$crop <- crops[rabi$code]
	rabi$crop[rabi$code %in% 18] <- "pigeon pea"
	kharif$intercrops <- ifelse(kharif$code %in% 18, "pigeon pea", NA)
	rabi$intercrops <- ifelse(rabi$code %in% 10:11, "mustard", ifelse(rabi$code %in% 18, "maize", NA))
	mustard <- rabi[rabi$code %in% 10:11, ]
	mustard$output <- r1$MUSTARD[r1$RCROP %in% 10:11] * 100
	mustard$intercrops <- mustard$crop
	mustard$crop <- "mustard"
	mustard$variety <- NA
	mustard <- mustard[!is.na(mustard$output), ]
	# the second record of crops that grow in both seasons
	rabi <- rabi[!rabi$code %in% c(3, 5), ]
	d1 <- rbind(kharif, rabi, mustard)
	d1 <- d1[!is.na(d1$crop), ]
	d1$yield <- d1$output / d1$area
	d1$yield[d1$output == 0 | (d1$crop == "mustard" & d1$yield > 1000)] <- NA
	d1$season[d1$crop == "sugarcane"] <- NA
	d1$season[d1$crop == "pigeon pea"] <- "kharif"
	long <- d1$crop %in% c("sugarcane", "pigeon pea")
	d1$planting_date <- ifelse(d1$crop == "sugarcane", NA, "2004")
	d1$harvest_date <- ifelse(d1$season %in% "rabi" | long, "2005", "2004")
	d1$hhid <- paste(d1$adm2, d1$id, sep="-")

	## inputs and costs of one parcel (AOL is the area in bigha)
	r4$IOPL[r4$IDNO == 17] <- 5
	days <- r5[c("IDNO", "KTLABD", "RTLABD")]
	r4 <- merge(r4, days, by="IDNO")
	inputs <- lapply(c("K", "R"), \(s) {
		x <- r4[paste0(s, c("CROP", "NMTIL", "PLOEX", "SEEDQ", "SEEDCST", "UREAQ", "UREACST", "PHOSQ", "PHOSCST", "IRIGCST", "TWEED", "TPRODXN", "CROPVAL", "TLABD"))]
		names(x) <- c("crop", "till", "plough", "seed", "seedcost", "urea", "ureacost", "phos", "phoscost", "irrigation", "weeding", "production", "value", "labour")
		ha <- r4$AOL * 0.1
		dap <- x$phoscost / x$phos >= 8
		phos <- x$phos > 0
		data.frame(
			id = r4$IDNO,
			number = r4$IOPL,
			season = ifelse(s == "K", "kharif", "rabi"),
			crop = crops[x$crop],
			land_prep_times = as.integer(x$till),
			land_prep_cost = ifelse(x$plough == 0, NA, x$plough / ha),
			seed_rate = x$seed / ha,
			seed_cost = x$seedcost / ha,
			fertilizer_used = TRUE,
			fertilizer_type = ifelse(phos, ifelse(dap, "DAP;urea", "SSP;urea"), "urea"),
			fertilizer_amount = (x$urea + x$phos) / ha,
			N_fertilizer = (x$urea * 0.46 + ifelse(phos & dap, x$phos * 0.18, 0)) / ha,
			P_fertilizer = ifelse(phos, x$phos * ifelse(dap, 0.46, 0.16) / 2.29, 0) / ha,
			fertilizer_cost = (x$ureacost + x$phoscost) / ha,
			irrigation_cost = x$irrigation / ha,
			weeding_times = as.integer(x$weeding),
			labour = x$labour,
			crop_price = x$value / x$production / 100,
			crop_value = x$value / ha
		)
	})
	inputs <- do.call(rbind, inputs)
	# rates that are the total of another area
	inputs$seed_rate[inputs$crop == "wheat" & inputs$seed_rate < 50] <- NA
	d1 <- merge(d1, inputs, by=c("id", "number", "season", "crop"), all.x=TRUE)
	# the table of costs has the name of the wheat variety
	i <- is.na(d1$variety) & d1$crop == "wheat" & !is.na(d1$seed_cost)
	d1$variety[i] <- r4$RVAR[match(d1$id[i], r4$IDNO)]

	house <- merge(
		data.frame(id = r2$IDNO, sex = c("male", "female")[r2$SEX], age = r2$AGE, education_years = r2$EDUC, hh_size = r2$HHSIZE),
		data.frame(id = r3$IDNO, farmland = r3$SLNDHLDG * 0.1), by="id")
	d1 <- merge(d1, house, by="id", all.x=TRUE)
	d1$location <- ifelse(d1$adm2 == "Faizabad", "Bhola Pandey Ka Purwa", NA)

	## near Lucknow, 2006-07; yields and inputs are per bigha
	bigha <- 0.404686 / 1.5
	n <- ave(r9$HHNO, r9$HHNO, r9$PRCLIDNTY, FUN=seq_along)
	parcel <- data.frame(id = r9$HHNO, field_id = paste0(r9$PRCLIDNTY, c("", "b", "c")[n]))
	d2 <- rbind(
		data.frame(parcel, season = "kharif", crop = ifelse(r9$CULFCRPG %in% 50, "rice", NA), area = r9$KAREA * bigha, output = r9$CULFHKG),
		data.frame(parcel, season = "rabi", crop = ifelse(r9$CULSCRPG %in% 1, "wheat", NA), area = r9$RAREA * bigha, output = r9$CULSHKG)
	)
	d2 <- d2[!is.na(d2$crop), ]
	d2$key <- 1:nrow(d2)

	x <- r10[!is.na(r10$HHNO), ]
	x$UREAAMT[x$UREAAMT >= 200] <- NA
	x$SEEDAMT[x$SEEDAMT > c(15, 70)[x$CROPNAME]] <- NA
	x$IRIGCST[x$IRIGCST > 1000] <- NA
	phos <- !is.na(x$PHOSAMT)
	dap <- x$PHOSPRC >= 8
	inputs <- data.frame(
		id = x$HHNO,
		crop = c("rice", "wheat")[x$CROPNAME],
		reported = x$YIELD,
		land_prep_times = as.integer(x$TPLOUGH),
		seed_rate = x$SEEDAMT / bigha,
		seed_cost = x$SEEDAMT * x$SEEDPRC / bigha,
		fertilizer_used = TRUE,
		fertilizer_type = ifelse(!phos, "urea", ifelse(is.na(dap), "unknown;urea", ifelse(dap, "DAP;urea", "SSP;urea"))),
		fertilizer_amount = (x$UREAAMT + ifelse(phos, x$PHOSAMT, 0)) / bigha,
		N_fertilizer = (x$UREAAMT * 0.46 + ifelse(phos, x$PHOSAMT * ifelse(dap, 0.18, 0), 0)) / bigha,
		P_fertilizer = ifelse(phos, x$PHOSAMT * ifelse(dap, 0.46, 0.16) / 2.29, 0) / bigha,
		fertilizer_cost = (x$UREAAMT * x$UREAPRC + ifelse(phos, x$PHOSAMT * x$PHOSPRC, 0)) / bigha,
		irrigated = TRUE,
		irrigation_number = as.integer(x$NIRIG),
		irrigation_cost = x$IRIGCST / bigha,
		weeding_times = as.integer(x$NWEED),
		crop_price = x$PRCTON / 1000
	)
	link <- merge(d2[c("key", "id", "crop", "area", "output")], inputs, by=c("id", "crop"))
	link$misfit <- abs(link$output - link$reported)
	link <- link[order(link$id, link$crop, link$misfit, -link$area), ]
	link <- link[!duplicated(link[c("id", "crop")]), ]
	d2 <- merge(d2, link[!names(link) %in% c("id", "crop", "area", "output", "misfit")], by="key", all.x=TRUE)
	d2$output <- ifelse(is.na(d2$output), d2$reported, d2$output)
	d2$yield <- ifelse(d2$output == 0, NA, d2$output * 100 / bigha)
	d2$adm2 <- "Unnao"
	d2$hhid <- paste("Unnao", d2$id, sep="-")
	d2$planting_date <- "2006"
	d2$harvest_date <- ifelse(d2$season == "rabi", "2007", "2006")

	head <- r7[r7$MEMRELXN %in% 1, ]
	head <- head[!duplicated(head$HHNO), ]
	house <- merge(data.frame(id = r6$HHNO, hh_size = r6$HHSize), data.frame(id = r8$HHNO, farmland = r8$OWNLNDHA), by="id")
	house <- merge(house, data.frame(id = head$HHNO, sex = c("male", "female")[head$SEX], age = head$AGE, education_years = ifelse(head$EDUC > 20, NA, head$EDUC)), by="id", all.x=TRUE)
	d2 <- merge(d2, house, by="id", all.x=TRUE)

	d <- carobiner::bindr(d1, d2)
	d$field_size <- d$area
	parts <- c("rice"="grain", "wheat"="grain", "maize"="grain", "sugarcane"="stems", "potato"="tubers", "forage crop"="aboveground biomass", "berseem clover"="aboveground biomass")
	d$yield_part <- ifelse(d$crop %in% names(parts), parts[d$crop], "seed")
	d$yield_isfresh <- TRUE
	d$currency <- "INR"
	d$trial_id <- d$hhid
	d$country <- "India"
	d$adm1 <- "Uttar Pradesh"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	geo <- data.frame(
		adm2 = c("Faizabad", "Sultanpur", "Unnao"),
		longitude = c(82.0705, 82.2174, 80.50),
		latitude = c(26.6347, 26.2471, 26.55),
		geo_uncertainty = c(41713, 47748, 45000),
		geo_source = c("GADM 4.1, adm2", "GADM 4.1, adm2", "LLM memory"),
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d[c("id", "number", "code", "area", "output", "key", "reported")] <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
