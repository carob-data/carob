# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_rent: rent paid for the land, in kind and in cash (currency/ha)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_seed: amount of the crop kept for seed (kg)
# crop_amount_stored: amount of the crop that was stored (kg)
# crop_amount_labour: amount of the crop used as payment for harvesting, threshing and other labour (kg)

carob_script <- function(path) {

"
A Survey on Livelihood System of Rural Household in the Philippines

The study examines the changes in the livelihood of the rural household that comprises data on household's basic information, migration, landholdings, costs and return of rice production, sources of income, borrowing, lending, assets holding, decision making in farming, calamity and accident and the coping mechanism, Integrated Pest Management (IPM), formal and informal relationship with different agencies/institutions, and about trust and sociability.
"

	issues <- "
	Codes of villages, seasons and crops are not in the codebook; they were derived from the data (see the notes).
	The year of the seasons is not certain; households in Iloilo refer to the wet season of 2001, others probably to 2000.
	Production in sheet COSRET4 is up to 40 times too high for Signe and differs for Pandan; sheet PRODISP was used.
	Sheet COSRET has data for one parcel per household, and only for the dry season in Gabaldon.
	Labour for land preparation is mostly missing in Tubuan, where it is paid by contract.
"

	notes <- "
	Survey of farm households in four villages: Tubuan, Gabaldon, Signe and Pandan.
	The same villages were surveyed in 1992 (doi:10.7910/DVN/26294) and 1996 (doi:10.7910/DVN/26295), with the same household codes.
	One record per household, season, parcel and crop.
	Village codes are as in the earlier surveys: the household heads have the same sex and are 5 years older than in 1996.
	Season 1 is wet, 2 is dry, and 3 is the third crop: the harvests are those by season in the sheet with the parcels.
	Planting date is the year of the season: 2000 (wet) and 2001 (dry) for Tubuan and Gabaldon, and 2001 for Signe and Pandan.
	Harvests that are only in the sheet with the parcels (OPAR) or with the costs (COSRET4) were added.
	Other crops than rice are from the sheet with the parcels; most do not have a harvest.
	Two parcels without a crop were removed; yield is NA for other parcels with a harvest of 0 (7).
	The larger area in the sheet with the parcels was used for four parcels with yields above 8 t/ha.
	The area of a parcel of household 355 (Gabaldon, wet) was changed from 12.5 to 0.5 ha, as in the sheet with the parcels.
	Yields below 50 kg/ha (3) and of 4800 kg/ha for mung bean (1) are NA.
	Inputs were matched with a parcel by number, area or harvest; costs and rates use the area in the sheet with the inputs.
	Fertilizer in the data is kg of nutrients from 16-20-0 (N and P2O5), 14-14-14 and straight N; the amounts are whole bags.
	The N from ammonium sulfate in Signe is not separate from urea; its price was used to identify it.
	N, P and K are NA if a product without a known grade was used, or if the cost shows that a product is missing.
	Nitrogen of household 607 was changed from 230 to 4.6 kg (10 kg of urea), as its price shows.
	Equipment cost is for threshing in Tubuan, for land preparation in Gabaldon and Pandan, and for both in Signe.
	Seed rates above 500 or below 10 kg/ha, and the 794 kg N/ha of household 255, are NA. Seed cost in Gabaldon is a price per kg.
	Land rent is the amount of rice that was paid times its price.
	Numbers instead of variety names are codes of the 1992 survey in Signe, and NA in the other villages.
	Coordinates are the centroids of the villages (barangays).
	NOT PROCESSED
	Amount of the losses, normal, highest and lowest yields, and payment of irrigation, pumps and debts in kind.
	Number of pesticide sprays; other costs (fuel) in Gabaldon; food for labourers; cost and use of labour in Signe and Pandan (mostly empty).
	Trees, livestock, assets, income, credit, health, IPM opinions and other household members.
"

	uri <- "doi:10.7910/DVN/26227"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 70
	)

	missing <- c("", ".", "?", "-99", "recall", "for recall", "pl", "100 (lata)", "1/2 liter relo", "1 l cymbus", 
		"19 liters diesel", "10 liters diesel", "1 liter")
	read_sheet <- function(filename, sheet, skip) {
		f <- ff[basename(ff) == filename]
		r <- carobiner::read.excel(f, sheet=sheet, skip=skip, col_types="text", na=missing)
		r <- r[!is.na(r$HHNO), ]
		names(r)[names(r) == "VILL"] <- "VIL"
		names(r) <- sub("^(NPKKG|NPKPR)[.]{3}(9|10)$", "\\1", names(r))
		# two records of Pandan without a village
		r$VIL[is.na(r$VIL) & (r$HHNO %in% c("629", "637"))] <- "4"
		r$hhid <- paste(r$VIL, r$HHNO, sep="_")
		r
	}
	r1 <- read_sheet("COSRET1-M.xls", "All", 5)
	r2 <- read_sheet("COSRET2-M.xls", "All", 5)
	r3 <- read_sheet("COSRET3-M.xls", "All", 5)
	r4 <- read_sheet("COSRET4-M.xls", "All", 5)
	r5 <- read_sheet("COSRET2-M.xls", "PANDAN", 6)
	r6 <- read_sheet("PRODISP.xls", "all", 5)
	r7 <- read_sheet("OPAR.xls", "All", 5)
	r8 <- read_sheet("HUCAP.xls", "All", 5)

	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	row_sum <- function(...) apply(cbind(...), 1, sum_na)
	seasons <- c("wet", "dry", "third")

	## all parcels with rice
	na_zero <- function(x) ifelse(is.na(x), 0, as.numeric(x))
	d <- data.frame(
		hhid = r6$hhid,
		season = seasons[as.integer(r6$SSN)],
		parcel = r6$PARNO,
		crop = "rice",
		field_size = round(as.numeric(r6$AREA), 4),
		harvest = as.numeric(r6$PRODKG),
		crop_price = as.numeric(r6$"P/KG"),
		rent = na_zero(r6$LDRENT),
		crop_amount_sold = na_zero(r6$OPSHARE),
		crop_amount_consumed = na_zero(r6$OPCONSM),
		crop_amount_seed = na_zero(r6$OPSEED),
		crop_amount_stored = na_zero(r6$STOCK),
		crop_amount_labour = na_zero(r6$THRSHR) + na_zero(r6$HVSHR) + na_zero(r6$PORSHR) + na_zero(r6$BLWSHR)
	)
	# use of the harvest not reported
	i <- is.na(r6$OPERATOR)
	d[i, c("crop_amount_sold", "crop_amount_consumed", "crop_amount_seed", "crop_amount_stored")] <- NA
	# parcels without a crop
	d <- d[!(d$harvest == 0 & (d$hhid %in% c("3_208", "3_261"))), ]
	d$harvest[d$harvest == 0] <- NA

	## parcels, with crops by season
	crops <- c("1"="rice", "2"="vegetable", "3"="mung bean", "4"="eggplant", "5"="maize", "6"="onion", "7"="bitter gourd", "8"="groundnut")
	names(r7)[names(r7) == "crop"] <- "CROPD"
	tenure <- c("1"="share tenant", "2"="leasehold", "3"="certificate of land transfer", "4"="emancipation patent", "5"="owned",
		"6"="mortgaged in", "7"="borrowed", "8"="seasonal renter")
	topography <- c("1"="upland", "2"="lowland, not flooded", "3"="lowland, flooded 30 to 100 cm", "4"="lowland, flooded above 100 cm",
		"5"="upland and lowland", "1,2"="upland and lowland", "2,3"="lowland, flooded 30 to 100 cm")
	texture <- c("1"="clay", "2"="loam", "3"="sand", "4"="sandy loam", "5"="sandy clay")
	lifting <- c("1"="gravity", "2"="motorized pump", "3"="none", "4"="gravity;motorized pump", "5"="motorized pump", "1,2"="gravity;motorized pump",
		"2&4"="gravity;motorized pump", "2,4"="gravity;motorized pump", "4,2"="gravity;motorized pump", "2,3"="motorized pump")
	parcels <- data.frame(
		hhid = r7$hhid,
		round = r7$SSON,
		parcel = r7$PARNO,
		parcel_size = round(as.numeric(r7$AREA), 4),
		land_tenure = unname(tenure[r7$TENR]),
		landscape_position = unname(topography[r7$TOPOG]),
		soil_texture = unname(texture[r7$SLTYPE]),
		irrigation_lifting = unname(lifting[r7$IRGSRC])
	)
	get_crop <- function(season, crop, variety, harvest) {
		x <- data.frame(parcels, season=season, crop=unname(crops[crop]), name=variety, harvest=harvest)
		x$crop[is.na(x$crop) & !is.na(harvest) & grepl("^R?[Cc]?[0-9]+$", variety)] <- "rice"
		# in Gabaldon, the parcels are listed by season
		x[!grepl("^2_", x$hhid) | is.na(x$round) | (x$round == match(season, seasons)), ]
	}
	x <- rbind(get_crop("wet", r7$CROPW, r7$RIVARW, r7$PRODAW), get_crop("dry", r7$CROPD, r7$RIVARD, r7$PRODAD), 
				get_crop("third", r7$CROP3, r7$RIVAR3, r7$PRODA3))
	x$round <- NULL
	# in kg, or in other units
	x$harvest[which(x$harvest == "420 kgs")] <- "420"
	x$harvest[x$harvest %in% c("25 gts", "1500 pcs", "6 gts", "2kgs", "8 sacks", "27 sacks", "standing crop")] <- NA
	x$harvest <- as.numeric(x$harvest)
	x$harvest[which(x$harvest == 0)] <- NA

	# match the parcels: by number, or by area and harvest
	x$id <- 1:nrow(x)
	d$id <- NA
	for (i in 1:nrow(d)) {
		j <- which(x$hhid == d$hhid[i] & x$season == d$season[i])
		area <- abs(x$parcel_size[j] - d$field_size[i]) < 0.05
		harvest <- (abs(x$harvest[j] - d$harvest[i]) < (0.1 * d$harvest[i])) %in% TRUE
		number <- (x$parcel[j] == d$parcel[i]) %in% TRUE
		score <- 2 * number + 2 * harvest + area
		if (any(score > 1)) d$id[i] <- x$id[j[which.max(score)]]
	}
	d <- merge(d, x[c("id", "name", "parcel_size")], by="id", all.x=TRUE)

	# the area planted is not correct
	i <- (d$hhid == "2_355" & d$season == "wet" & d$field_size == 12.5)
	i <- i | ((d$harvest / d$field_size) > 8000 & d$parcel_size > (1.4 * d$field_size)) %in% TRUE
	d$field_size[i] <- d$parcel_size[i]

	# parcels that are not in the first sheet
	add <- x[!(x$id %in% d$id) & !is.na(x$crop), ]
	add <- add[add$crop != "rice" | !is.na(add$harvest), ]
	add$field_size <- add$parcel_size
	# the same harvest, listed with another parcel number
	same <- sapply(1:nrow(add), function(i) {
		any((d$hhid == add$hhid[i] & d$season == add$season[i] & add$crop[i] == "rice" & abs(d$harvest - add$harvest[i]) < 1) %in% TRUE)
	})
	# 2310 kg from 0.25 ha is 225.5 kg from 0.125 ha in the first sheet
	same <- same | (add$hhid == "3_204" & add$season == "wet")
	add <- add[!same, ]

	# households that are not in the other sheets
	key <- function(hhid, season) paste(hhid, season)
	y <- data.frame(hhid=r4$hhid, season=seasons[as.integer(r4$SSN)], parcel="1", crop="rice", 
			field_size=round(as.numeric(r4$AREA), 4), harvest=as.numeric(r4$PRODKG), crop_price=as.numeric(r4$PRICEKG))
	y$name <- r1$RVAR[match(key(r4$hhid, r4$SSN), key(r1$hhid, r1$SSN))]
	i <- match(tolower(y$name), c("mung", "mongo", "eggplant"))
	y$crop[!is.na(i)] <- c("mung bean", "mung bean", "eggplant")[i[!is.na(i)]]
	y <- y[which(y$harvest > 0 & !(key(y$hhid, y$season) %in% key(c(d$hhid, add$hhid), c(d$season, add$season)))), ]
	d <- carobiner::bindr(d, add[c("id", "hhid", "parcel", "season", "crop", "name", "harvest", "field_size")], y)
	d$crop_price[which(d$crop_price == 0)] <- NA

	d <- merge(d, x[c("id", "land_tenure", "landscape_position", "soil_texture", "irrigation_lifting")], by="id", all.x=TRUE)
	d$record <- 1:nrow(d)
	d$yield <- d$harvest / d$field_size
	d$yield[which(d$yield < 50)] <- NA
	# 1200 kg of mung bean from 0.25 ha
	d$yield[which(d$crop == "mung bean" & d$yield > 4000)] <- NA
	d$land_rent <- d$rent * d$crop_price / d$field_size
	d$land_rent[(d$land_rent %in% 0) & !(d$land_tenure %in% "owned")] <- NA

	## inputs, for one parcel per household and season
	r3 <- r3[!(duplicated(key(r3$hhid, r3$SSN), fromLast=TRUE)), ]
	i1 <- match(key(r2$hhid, r2$SSN), key(r1$hhid, r1$SSN))
	i3 <- match(key(r2$hhid, r2$SSN), key(r3$hhid, r3$SSN))
	i4 <- match(key(r2$hhid, r2$SSN), key(r4$hhid, r4$SSN))
	i5 <- match(key(r2$hhid, r2$SSN), key(r5$hhid, r5$SSON))
	r1 <- r1[i1, ]
	r3 <- r3[i3, ]
	r4 <- r4[i4, ]
	r5 <- r5[i5, ]
	village <- r2$VIL
	r2$NKG[r2$hhid == "2_607"] <- "4.6"
	inp <- data.frame(
		hhid = r2$hhid,
		season = seasons[as.integer(r2$SSN)],
		area = round(as.numeric(r2$AREA), 4),
		harvest = as.numeric(r4$PRODKG),
		name = r1$RVAR,
		N = na_zero(r2$NKG),
		NP = na_zero(r2$NPKG),
		NPK = na_zero(r2$NPKKG),
		N_price = as.numeric(r2$NPR),
		fertilizer_cost = as.numeric(r2$FRTCOST),
		irrigation_source = r2$IRGSRC,
		irrigation_cost = row_sum(as.numeric(r2$IRGCOST), as.numeric(r2$IRGGOV)),
		land_prep_times = as.integer(as.numeric(r1$NUMTILL)),
		seed_rate = as.numeric(r1$AMTSEED),
		seed_cost = as.numeric(r1$SEDCOST),
		planting_cost = as.numeric(r1$CELABC),
		herbicide_cost = as.numeric(r3$HRBCOST),
		pesticide_cost = as.numeric(r3$PSTICOST),
		weeding_times = as.integer(as.numeric(r3$NOWEED)),
		harvest_cost = ifelse(village == "3", as.numeric(r4$WAGEHV), as.numeric(r4$HVLABC)),
		equipment_cost = row_sum(ifelse(is.na(r1$TCOSTLP), as.numeric(r1$TRCOST), as.numeric(r1$TCOSTLP)), as.numeric(r4$THRENTAL)),
		pest = tolower(r4$NMPEST)
	)
	i <- which(village == "2")
	inp$seed_cost[i] <- inp$seed_cost[i] * inp$seed_rate[i]
	inp$seed_cost[which(inp$seed_cost > (40 * inp$seed_rate))] <- NA
	inp$seed_rate[which(inp$seed_rate == 0)] <- NA

	# fertilizer. No data if all values are missing
	recorded <- !(is.na(r2$NKG) & is.na(r2$NPKG) & is.na(r2$NPKKG) & is.na(r2$FRTCOST) & is.na(r2$TOINORFRT))
	types <- cbind(r5$FRTYPE1, r5$FRTYPE2, r5$FRTYPE3)
	# ammonium sulfate is included in N
	i <- r2$FRTYPE1 %in% "21-0-0" & abs(inp$NPK - 0.21 * na_zero(r2$FRTKG1)) < 0.1
	inp$NPK[i] <- 0
	DAS <- rowSums(types == "21-0-0", na.rm=TRUE) > 0
	amount <- cbind(as.numeric(r5$FRTKG1), as.numeric(r5$FRTKG2), as.numeric(r5$FRTKG3))
	amount[is.na(amount) | !(types %in% "21-0-0")] <- 0
	DAS_N <- 0.21 * rowSums(amount)
	# the price of N is higher in ammonium sulfate
	i <- !DAS & village == "3" & (inp$N_price > 24) %in% TRUE
	DAS[i] <- TRUE
	DAS_N[i] <- inp$N[i]
	products <- cbind(
		ifelse((inp$N - DAS_N) > 1, "urea", NA),
		ifelse(DAS, "DAS", NA),
		ifelse(inp$NP > 0, "NP", NA),
		ifelse(inp$NPK > 0, "NPK", NA),
		ifelse(rowSums(matrix(types %in% c("crop giant", "vigor", "biotrissol"), ncol=3)) > 0, "foliar", NA)
	)
	# grade not known
	other <- rowSums(matrix(types %in% c("gronell", "20-10", "forovert", "nitrohert", "nitrofert", "17-0-17", "17-42-0"), ncol=3)) > 0
	# the total cost includes a product that is not in the data (in Signe and Pandan)
	value <- inp$N * ifelse(inp$N_price %in% c(0, NA), 19, inp$N_price) + inp$NP * 24 + inp$NPK * 21
	other <- other | (village %in% c("3", "4") & (inp$fertilizer_cost > (1.2 * value + 50)) %in% TRUE & rowSums(!is.na(products)) < 3)
	products <- cbind(products, ifelse(other, "unknown", NA))
	inp$fertilizer_type <- apply(products, 1, function(x) if (all(is.na(x))) "none" else paste(sort(x), collapse=";"))
	inp$fertilizer_type[!recorded] <- NA
	inp$N_fertilizer <- inp$N + inp$NP * 16/36 + inp$NPK / 3
	inp$P_fertilizer <- (inp$NP * 20/36 + inp$NPK / 3) / 2.29
	inp$K_fertilizer <- (inp$NPK / 3) / 1.2051
	inp[!recorded | other, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	# the cost does not include urea in Tubuan and Gabaldon
	i <- which(village == "1")
	inp$fertilizer_cost[i] <- as.numeric(r2$UREAKG[i]) * as.numeric(r2$UREAPR[i]) + inp$fertilizer_cost[i]
	i <- which(village == "2")
	inp$fertilizer_cost[i] <- inp$N[i] * inp$N_price[i] + as.numeric(r2$TOINORFRT[i])
	# 230 kg in the data
	inp$fertilizer_cost[r2$hhid == "2_607"] <- 0.391 * 230 + 180
	inp$fertilizer_cost[which(inp$fertilizer_type != "none" & inp$fertilizer_cost < (0.5 * value))] <- NA

	# labour in days, complete for Tubuan and Gabaldon only
	inp$labour_family <- na_zero(r1$FLABLP) + na_zero(r1$FLABCE) + na_zero(r2$FLABFRT) + na_zero(r3$FLABHW) + na_zero(r3$FLABSP) + na_zero(r4$FLABHV) + na_zero(r4$FLABTH)
	inp$labour_hired <- na_zero(r1$HLABLP) + na_zero(r1$HLABCE) + na_zero(r2$HLABBFRT) + na_zero(r3$HLABHW) + na_zero(r3$HLABSP) + na_zero(r4$HLABHV) + na_zero(r4$HLABTH)
	i <- !(village %in% c("1", "2")) | is.na(r1$HLABCE) | is.na(r3$HLABHW) | is.na(r4$HLABHV) | is.na(r4$HLABTH)
	inp[i, c("labour_family", "labour_hired")] <- NA
	inp$labour <- inp$labour_family + inp$labour_hired

	# amounts per ha
	inp$area[is.na(inp$area)] <- round(as.numeric(r1$AREA[is.na(inp$area)]), 4)
	# these parcels are 0.2 ha, not 0.1 ha
	inp$area[(inp$hhid == "1_48" & inp$season == "dry") | (inp$hhid == "1_203" & inp$season == "wet")] <- 0.2
	v <- c("N_fertilizer", "P_fertilizer", "K_fertilizer", "seed_rate", "labour_family", "labour_hired", "labour", grep("_cost$", names(inp), value=TRUE))
	inp[v] <- inp[v] / inp$area
	inp$seed_rate[which(inp$seed_rate > 500 | inp$seed_rate < 10)] <- NA
	inp$seed_cost[which(inp$seed_cost > 10000)] <- NA
	inp$weeding_times[which(inp$weeding_times > 5)] <- NA
	# 794 kg N per ha
	i <- which(inp$hhid == "2_255" & inp$season == "dry")
	inp[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")] <- NA

	# rice with inputs but without a harvest
	i <- !(key(inp$hhid, inp$season) %in% key(d$hhid, d$season)) & !is.na(inp$area) & !(inp$fertilizer_type %in% c("none", NA))
	planted <- data.frame(inp[i, c("hhid", "season")], parcel="1", crop=ifelse(inp$name[i] %in% "eggplant", "eggplant", "rice"), field_size=inp$area[i], record=nrow(d) + 1:sum(i))
	d <- carobiner::bindr(d, planted)

	# the parcel: with the same area or harvest; or all parcels if the total area is the same
	inp$id <- 1:nrow(inp)
	d$input <- NA
	for (i in 1:nrow(inp)) {
		j <- which(d$hhid == inp$hhid[i] & d$season == inp$season[i])
		if (length(j) == 0 || is.na(inp$area[i])) next
		area <- abs(d$field_size[j] - inp$area[i]) < 0.05
		size <- (abs(d$parcel_size[j] - inp$area[i]) < 0.05) %in% TRUE
		harvest <- (abs(d$harvest[j] - inp$harvest[i]) < (0.02 * inp$harvest[i])) %in% TRUE
		score <- 4 * area + 4 * harvest + 2 * size + (d$parcel[j] %in% "1")
		if (max(score) > 1) {
			d$input[j[which.max(score)]] <- inp$id[i]
		} else if (all(d$crop[j] == "rice") && abs(sum(d$field_size[j]) - inp$area[i]) < (0.1 * inp$area[i])) {
			d$input[j] <- inp$id[i]
		}
	}
	names(inp)[names(inp) == "name"] <- "input_name"
	d <- merge(d, inp[!(names(inp) %in% c("hhid", "season", "area", "harvest", "N", "NP", "NPK", "N_price"))], by.x="input", by.y="id", all.x=TRUE)
	d$plot_labour <- d$labour * d$field_size
	d$plot_labour_hired <- d$labour_hired * d$field_size
	d$plot_labour_hh <- d$labour_family * d$field_size
	d$fertilizer_used <- d$fertilizer_type != "none"
	d$herbicide_used <- d$herbicide_cost > 0
	d$pesticide_used <- d$pesticide_cost > 0

	i <- is.na(d$irrigation_lifting)
	d$irrigation_lifting[i] <- lifting[d$irrigation_source[i]]
	d$irrigated <- d$irrigation_lifting != "none"
	d$irrigation_source <- ifelse(d$irrigation_lifting == "none", "none", ifelse(grepl("gravity", d$irrigation_lifting), "canal", "unknown"))
	d$irrigation_lifting[!d$irrigated] <- NA

	# pests reported with the losses
	pests <- c("uban"="pests", "rats"="rodents", "tungro"="disease", "rats & birds"="birds;rodents", "rats, lodging"="other;rodents")
	d$stress <- ifelse(is.na(d$pest), NA, ifelse(d$pest %in% names(pests), pests[d$pest], "pests"))

	## standardized names of varieties
	varieties <- c("masipag"="Masipag", "sipag"="Masipag", "bordagol"="Bordagol", "burdagol"="Bordagol", "kinarbao"="Kinarbao", 
		"kinarbaw"="Kinarbao", "kinarbawputot"="Kinarbao Putot", "malagkit"="Malagkit", "pilit"="Malagkit", "glutinousrice"="Malagkit", 
		"fancyrice"="Fancy rice", "superrice"="Super rice", "superice"="Super rice", "magnolia"="Magnolia", "rumble"="Rumble", 
		"thailand"="Thailand", "thailandrice"="Thailand", "b6"="B6", "ri28"="IR28", "pioneer"="Pioneer")
	# codes of the 1992 survey
	codes <- c("1"="ir64", "9"="rc4", "41"="kinarbawputot", "62"="rc10", "99"="rc14", "120"="rc28")
	d$name[which(d$name == "fallow")] <- NA
	d$name <- ifelse(is.na(d$name), d$input_name, d$name)
	d$variety <- sapply(1:nrow(d), function(i) {
		if (is.na(d$name[i]) || !(d$crop[i] %in% c("rice", "maize"))) return(NA)
		x <- unlist(strsplit(tolower(gsub("[ -]", "", d$name[i])), "[,/&]"))
		if (grepl("^3_", d$hhid[i])) x <- ifelse(x %in% names(codes), codes[x], x)
		# rc28&82
		if (length(x) == 2 && grepl("^rc", x[1])) x[2] <- sub("^([0-9])", "rc\\1", x[2])
		x <- ifelse(grepl("^(rc|r|c)[0-9]+$", x), sub("^(rc|r|c)", "PSB Rc", x), 
			ifelse(grepl("^ir[0-9]+$", x), toupper(x), varieties[x]))
		if (anyNA(x)) NA else paste(sort(unique(x)), collapse=";")
	})

	## household
	hh <- r8[r8$RLHH %in% "1", ]
	hh <- hh[!duplicated(hh$hhid), ]
	size <- stats::aggregate(list(hh_size=r8$MEMNO), r8["hhid"], function(x) length(unique(x)))
	dh <- data.frame(
		hhid = hh$hhid,
		is_head = TRUE,
		sex = c("male", "female")[as.integer(hh$GNDR)],
		age = as.numeric(hh$AGE),
		civil_status = c("single", "married", "widowed", "divorced", "separated", "married")[as.integer(hh$CSTAT)],
		education_years = as.numeric(sub("!", "", hh$EDUCYR))
	)
	dh$age[which(dh$age < 15)] <- NA
	dh <- merge(dh, size, by="hhid")
	d <- merge(d, dh, by="hhid", all.x=TRUE)
	land <- unique(x[c("hhid", "season", "parcel", "parcel_size", "land_tenure")])
	land <- stats::aggregate(list(cropland=land$parcel_size), land[c("hhid", "season")], sum)
	d <- merge(d, land, by=c("hhid", "season"), all.x=TRUE)
	d$cropland[which(d$cropland < d$field_size)] <- NA

	geo <- data.frame(
		village = c("1", "2", "3", "4"),
		location = c("Tubuan", "Gabaldon", "Signe", "Pandan"),
		adm2 = c("Pila", "Mu\u00f1oz", "Igbaras", "Dingle"),
		adm1 = c("Laguna", "Nueva Ecija", "Iloilo", "Iloilo"),
		latitude = c(14.2332, 15.7177, 10.7364, 10.9745),
		longitude = c(121.3483, 120.8692, 122.2629, 122.6609),
		geo_uncertainty = c(1500, 1766, 1385, 1258)
	)
	d$village <- substr(d$hhid, 1, 1)
	d <- merge(d, geo, by="village")
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps"
	d$geo_from_source <- FALSE
	d$country <- "Philippines"
	d$survey_year <- 2001L
	d$planting_date <- ifelse(d$village %in% c("1", "2") & d$season == "wet", "2000", "2001")

	d$yield_part <- unname(c("rice"="grain", "maize"="grain", "mung bean"="seed", "groundnut"="pod", "onion"="bulbs",
		"eggplant"="fruit", "bitter gourd"="fruit")[d$crop])
	d$yield_isfresh <- TRUE
	d$currency <- "PHP"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d <- d[order(d$record), ]
	d$record_id <- as.integer(1:nrow(d))
	d[c("village", "record", "input", "id", "parcel", "harvest", "rent", "name", "input_name", "parcel_size", "pest",
		"labour_family", "labour_hired")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
