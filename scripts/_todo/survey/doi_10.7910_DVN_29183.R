# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_rent: rent paid for the land, in kind and in cash (currency/ha)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_seed: amount of the crop kept for seed (kg)
# crop_amount_stored: amount of the crop that was stored (kg)
# crop_amount_labour: amount of the crop used as payment for harvesting, threshing and other labour (kg)

## NEW VALUES
# insecticide_product: endrin

carob_script <- function(path) {

"
Laguna Loop Survey (1965 - 1966)

The Laguna Loop survey is a farm household level data set collected by the IRRI - Agricultural Economics Department prior to the introduction of the high yielding varieties of rice. This initial survey refers to 1965 dry season - data that provided excellent benchmark information from rice farming respondents. The study was based upon a survey in which information was obtained regarding farm practices and costs and returns and other associated data related to rice production. The subsequent surveys have been taken every two to four years to note the pattern of adoption of the high yielding varieties, paddy yield, prices, various farming inputs, labor use, land tenure arrangement and the changes that have occurred in farming practices and costs and returns that have occurred overtime. These data are extremely useful historical records of the changes that have occurred during the four decades, the dynamic period of Philippine rice production. The sample farms are selected from the six municipalities in Laguna province - namely: Calauan, Bay, Calamba, Cabuyao, Sta. Rosa and Binan . In the later years - some of the farmers discontinue farming because their rice farms were converted into industrial and residential purpose. Hence, there was a reduction in the number of respondents per year or per season in the later years. Generally, the focal objective of this study is to track the changes in the farmer's rice technology, cultural practices, land tenure, mechanization, and labor practices that occurred during the survey period from 1965 to 2008. A number of publications, research papers, reports, and vast collections of Masters and Dissertations theses have already been published that utilized this very exhaustive panel data sets.
"

	issues <- "
	Ammophos of HH 204 has grade 0-0-60 in the source; N, P and K are NA.
	Areas in the 1965 sheets differ by household; it is not clear which area is correct (e.g. HH 128, 209 and 515).
	Active ingredients of Philippine pesticide brands were not checked with product labels.
	The codebook has no unit for the amount of seed; kg was used.
"

	notes <- "
	Data for the 1965 dry season and the 1966 wet season; the household members are from 1966.
	One record per parcel, season and crop; other crops than rice have no production data.
	Parcels in the Farmchar sheet that are not in the Production sheet have no yield or management data.
	Fallow land, fishponds and parcels without rice are not included.
	Households have the same code in all rounds of the Laguna Loop survey, so the datasets form a panel.
	Municipality is from the place of farm work in the 2007-08 round; other coordinates are the province centroid.
	Data of parcels with another number or area than in the Production sheet were matched (see to_match).
	Costs and labour per ha use the area of the sheet they are from.
	Labour is in person-days (persons x days x hours / 8) per parcel and season, over all operations.
	Costs of labour are NA if there was hired labour without a recorded payment.
	Weeding ('gama') was often paid with a share of the harvest; weeding_cost is then NA.
	Harvest cost includes the value of the rice paid for harvesting and threshing.
	P and K are from the grades (P2O5 and K2O); TOT_P and TOT_K were not used.
	Ammonium sulfate has 21% N and 24% S.
	N, P and K are NA if a fertilizer without a known grade was used, except for foliar and organic products.
	Parcels in the Fertilizer sheet without a brand had no fertilizer.
	Pesticides were reclassified by brand; unidentified brands are 'unknown'.
	Insecticides that were used against snails are included as molluscicide.
	Fertilizer and pesticide applications are also in the long table (DAP is days after transplanting).
	Dates without a year have the year of the season; dates with a week have the month only.
	Planting date is the transplanting date, or the year of the season if that is not known.
	Rice varieties written in different ways have one name; numbers and names that are not a variety are NA.
	The amount of rice that was stored seems to be the remainder of the harvest in some years.
	NOT PROCESSED
	Crop Care QTY and UNIT: amounts of product, without the concentration of the active ingredient.
	Production: rice paid as rent or for credit, and for other uses.
	Rodent control, and collection of snails by hand.
	Fuel, food and other costs of the operations; days of animal and machine use; price of inputs.
	Household members other than the head.
	Farmchar SHARE OUTPUT and PLANT SPACING; Crop Care DBT/DAT (dates of 1966 in four records).
"

	uri <- "doi:10.7910/DVN/29183"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "Loop Survey",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_date = "2026-10-29",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "Laguna Loop 1965-66.xlsx"]

	# read as text because of mixed dates and text in numeric columns
	# do not use unique(): identical rows are repeated operations, or an operation that was split over workers
	r1 <- carobiner::read.excel(f, sheet="Hninfo 1966", skip=3, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Farmchar DS65 and WS66", skip=3, col_types="text")
	r3 <- carobiner::read.excel(f, sheet="Land Preparation 65 and 66", skip=3, col_types="text")
	r4 <- carobiner::read.excel(f, sheet="Crop Establishment DS65 nd WS66", skip=3, col_types="text")
	r5 <- carobiner::read.excel(f, sheet="Crop Care DS65 and WS66", skip=3, col_types="text")
	r6 <- carobiner::read.excel(f, sheet="Fertilizer DS65 and WS66", skip=3, col_types="text")
	r7 <- carobiner::read.excel(f, sheet="HVt, Thr, Post harvest 65 & 66", skip=3, col_types="text")
	r8 <- carobiner::read.excel(f, sheet="Production DS65 and WS66", skip=3, col_types="text")
	r9 <- carobiner::read.excel(f, sheet="Seeds", skip=3, col_types="text")

	# the area is missing for two parcels
	i <- r7$SEASON == "WS" & r7$HHCODE %in% c("628", "629") & is.na(r7$FSIZE)
	r7$FSIZE[i] <- "1.5"
	# 8 bags of 45 kg
	i <- r6$HHCODE == "119" & r6$SEASON == "WS" & r6$BRAND %in% "14-14-14" & is.na(r6$QTYKG)
	r6$QTYKG[i] <- "360"

	seasons <- c("1"="wet", "2"="dry", "WS"="wet", "DS"="dry")
	keys <- c("hhid", "season", "plot_id", "field_size")
	# the columns that identify a parcel. The area is needed because parts of a parcel
	# with the same number can be used differently
	get_keys <- function(r) {
		data.frame(
			hhid = r$HHCODE,
			season = unname(seasons[toupper(r$SEASON)]),
			plot_id = r$PARNO,
			field_size = round(as.numeric(r$FSIZE), 4)
		)
	}
	# parcels with another number or area than in the Production sheet. "area" is the area that the data refer to
	to_match <- rbind(
		data.frame(season="dry", hhid="104", plot_id="1", field_size=3, to_plot="1", to_size=2.75, area=3),
		data.frame(season="dry", hhid="105", plot_id="1", field_size=2.5, to_plot="1", to_size=1.5, area=2.5),
		data.frame(season="dry", hhid="111", plot_id="1", field_size=2, to_plot="1", to_size=3.5, area=2),
		data.frame(season="dry", hhid="112", plot_id="1", field_size=4.5, to_plot="1", to_size=2.5, area=4.5),
		data.frame(season="dry", hhid="128", plot_id="1", field_size=3.5, to_plot="1", to_size=2, area=3.5),
		data.frame(season="dry", hhid="202", plot_id="1", field_size=2, to_plot="1", to_size=3, area=3),
		data.frame(season="dry", hhid="202", plot_id="2", field_size=1, to_plot="1", to_size=3, area=3),
		data.frame(season="dry", hhid="204", plot_id="1", field_size=2, to_plot="2", to_size=2, area=2),
		data.frame(season="dry", hhid="204", plot_id="2", field_size=4, to_plot="1", to_size=4, area=4),
		data.frame(season="dry", hhid="207", plot_id="1", field_size=2, to_plot="1", to_size=7, area=2),
		data.frame(season="dry", hhid="209", plot_id="1", field_size=4, to_plot="1", to_size=2, area=4),
		data.frame(season="dry", hhid="301", plot_id="1", field_size=4, to_plot="1", to_size=2, area=4),
		data.frame(season="dry", hhid="304", plot_id="1", field_size=2.5, to_plot="1", to_size=2.15, area=2.5),
		data.frame(season="dry", hhid="304", plot_id="1", field_size=2.5, to_plot="2", to_size=0.35, area=2.5),
		data.frame(season="dry", hhid="313", plot_id="1", field_size=3.2, to_plot="1", to_size=1.5, area=3.2),
		data.frame(season="dry", hhid="313", plot_id="1", field_size=3.2, to_plot="1", to_size=1.7, area=3.2),
		data.frame(season="dry", hhid="313", plot_id="2", field_size=1.7, to_plot="1", to_size=1.7, area=1.7),
		data.frame(season="dry", hhid="319", plot_id="1", field_size=0.7, to_plot="1", to_size=1, area=1),
		data.frame(season="dry", hhid="319", plot_id="2", field_size=0.3, to_plot="1", to_size=1, area=1),
		data.frame(season="dry", hhid="401", plot_id="1", field_size=2.67, to_plot="2", to_size=2.67, area=2.67),
		data.frame(season="dry", hhid="401", plot_id="2", field_size=0.33, to_plot="1", to_size=0.33, area=0.33),
		data.frame(season="dry", hhid="406", plot_id="1", field_size=3, to_plot="1", to_size=3.3, area=3),
		data.frame(season="dry", hhid="414", plot_id="1", field_size=1.2, to_plot="1", to_size=0.9, area=1.2),
		data.frame(season="dry", hhid="414", plot_id="1", field_size=1.2, to_plot="1", to_size=0.3, area=1.2),
		data.frame(season="dry", hhid="414", plot_id="2", field_size=0.9, to_plot="1", to_size=0.9, area=0.9),
		data.frame(season="dry", hhid="504", plot_id="1", field_size=3, to_plot="1", to_size=1.3, area=3),
		data.frame(season="dry", hhid="511", plot_id="1", field_size=1.5, to_plot="1", to_size=3.5, area=1.5),
		data.frame(season="dry", hhid="515", plot_id="1", field_size=4.5, to_plot="1", to_size=1, area=4.5),
		data.frame(season="dry", hhid="516", plot_id="1", field_size=3, to_plot="1", to_size=1, area=3),
		data.frame(season="dry", hhid="520", plot_id="1", field_size=1.5, to_plot="1", to_size=2, area=1.5),
		data.frame(season="dry", hhid="601", plot_id="1", field_size=2, to_plot="1", to_size=1, area=2),
		data.frame(season="dry", hhid="601", plot_id="2", field_size=1, to_plot="1", to_size=1, area=1),
		data.frame(season="dry", hhid="608", plot_id="1", field_size=1.3, to_plot="1", to_size=1.6, area=1.6),
		data.frame(season="dry", hhid="608", plot_id="2", field_size=0.3, to_plot="1", to_size=1.6, area=1.6),
		data.frame(season="dry", hhid="624", plot_id="1", field_size=1.7, to_plot="1", to_size=1.75, area=1.7),
		data.frame(season="dry", hhid="626", plot_id="1", field_size=1.25, to_plot="1", to_size=2.5, area=2.5),
		data.frame(season="dry", hhid="626", plot_id="2", field_size=1.25, to_plot="1", to_size=2.5, area=2.5),
		data.frame(season="dry", hhid="628", plot_id="1", field_size=1, to_plot="1", to_size=1.5, area=1.5),
		data.frame(season="dry", hhid="628", plot_id="2", field_size=0.5, to_plot="1", to_size=1.5, area=1.5),
		data.frame(season="dry", hhid="629", plot_id="1", field_size=1, to_plot="1", to_size=1.3, area=1.5),
		data.frame(season="dry", hhid="629", plot_id="1", field_size=0.5, to_plot="1", to_size=1.3, area=1.5),
		data.frame(season="dry", hhid="629", plot_id="2", field_size=0.5, to_plot="1", to_size=1.3, area=1.5),
		data.frame(season="dry", hhid="636", plot_id="2", field_size=2, to_plot="1", to_size=2, area=2),
		data.frame(season="dry", hhid="701", plot_id="1", field_size=1.8, to_plot="1", to_size=1.88, area=1.8),
		data.frame(season="dry", hhid="701", plot_id="1", field_size=2.21, to_plot="1", to_size=1.88, area=2.21),
		data.frame(season="dry", hhid="701", plot_id="1", field_size=2.21, to_plot="1", to_size=0.33, area=2.21),
		data.frame(season="dry", hhid="701", plot_id="1", field_size=2.25, to_plot="1", to_size=1.88, area=2.25),
		data.frame(season="dry", hhid="701", plot_id="1", field_size=2.25, to_plot="1", to_size=0.33, area=2.25),
		data.frame(season="dry", hhid="701", plot_id="2", field_size=0.33, to_plot="1", to_size=0.33, area=0.33),
		data.frame(season="dry", hhid="702", plot_id="1", field_size=2.83, to_plot="1", to_size=1.5, area=2.83),
		data.frame(season="dry", hhid="702", plot_id="2", field_size=0.33, to_plot="2", to_size=1, area=0.33),
		data.frame(season="dry", hhid="703", plot_id="2", field_size=0.5, to_plot="2", to_size=1.5, area=0.5),
		data.frame(season="wet", hhid="204", plot_id="1", field_size=2, to_plot="2", to_size=2, area=2),
		data.frame(season="wet", hhid="204", plot_id="2", field_size=4, to_plot="1", to_size=4, area=4),
		data.frame(season="wet", hhid="404", plot_id="1", field_size=1.3, to_plot="1", to_size=1.33, area=1.3),
		data.frame(season="wet", hhid="516", plot_id="1", field_size=1, to_plot="1", to_size=3, area=1),
		data.frame(season="wet", hhid="624", plot_id="1", field_size=1.75, to_plot="1", to_size=1.7, area=1.75),
		data.frame(season="wet", hhid="629", plot_id="1", field_size=1.3, to_plot="1", to_size=1.5, area=1.3),
		data.frame(season="wet", hhid="636", plot_id="1", field_size=2, to_plot="1", to_size=1, area=2),
		data.frame(season="wet", hhid="636", plot_id="1", field_size=2, to_plot="2", to_size=1, area=2)
	)
	match_parcels <- function(x) {
		x$area <- x$field_size
		# not if the parcel in the Production sheet also has its own records
		has_own <- paste(to_match$hhid, to_match$season, to_match$to_plot, to_match$to_size) %in% do.call(paste, x[keys])
		m <- to_match[!has_own, ]
		i <- do.call(paste, x[keys]) %in% do.call(paste, m[keys])
		y <- merge(x[i, names(x) != "area"], m, by=keys)
		y$plot_id <- y$to_plot
		y$field_size <- y$to_size
		rbind(x[!i, ], y[names(x)])
	}
	clean_text <- function(x) tolower(trimws(gsub(" +", " ", x)))
	num <- function(x) as.numeric(x)
	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	paste_na <- function(x) {
		x <- unlist(strsplit(x[!is.na(x)], ";"))
		if (length(x) == 0) NA else paste(sort(unique(x)), collapse=";")
	}
	min_na <- function(x) if (all(is.na(x))) NA else min(x, na.rm=TRUE)
	# aggregate variables (v) by parcel
	agg <- function(x, v, fun) {
		stats::aggregate(x[v], x[keys], fun)
	}

	# labour in person-days of 8 hours. Not from FAMMAN etc., because these are missing in some records
	person_days <- function(r, persons, days, hours) {
		x <- num(r[[persons]]) * num(r[[days]]) * num(r[[hours]]) / 8
		ifelse(is.na(x), 0, x)
	}
	get_labour <- function(r) {
		data.frame(
			plot_labour_hh = person_days(r, "NOPERFAM", "DAYFAM", "HRSFAM"),
			plot_labour_exchange = person_days(r, "NOPEREXC", "DAYEXC", "HRSEXC"),
			# hired and permanent labour
			plot_labour_hired = person_days(r, "NOPERHI", "DAYHIR", "HRSHIR") + person_days(r, "NOPERPHL", "DAYPHL", "HRSPHL")
		)
	}
	# the cost of labour is 0 if there was no hired labour, and unknown if there was, but there is no payment
	labour_cost <- function(r, pay) {
		hired <- get_labour(r)$plot_labour_hired > 0
		ifelse(!is.na(pay) & pay > 0, pay, ifelse(hired, NA, 0))
	}

	# dates are Excel numbers or text without a year. The year is from the season
	years <- c(wet=1966, dry=1965)

	get_date <- function(x, season) {
		x <- tolower(x)
		md <- rep(NA_character_, length(x))
		i <- grepl("^[0-9]{5}", x)
		md[i] <- format(as.Date(as.numeric(x[i]), origin="1899-12-30"), "%m-%d")
		months <- paste(tolower(month.abb), collapse="|")
		i <- grepl(months, x) & !i
		p <- gsub("(19|20)[0-9]{2}", "", x[i])
		mon <- match(regmatches(p, regexpr(months, p)), tolower(month.abb))
		# weeks are not used
		day <- ifelse(grepl("we|wk|last", p), "", sub("^[^0-9]*([0-9]{0,2}).*", "\\1", p))
		md[i] <- ifelse(day == "", sprintf("%02d", mon), sprintf("%02d-%02d", mon, as.integer(day)))
		mon <- as.integer(substr(md, 1, 2))
		year <- years[season] + ifelse(season == "wet" & mon <= 2, 1, ifelse(season == "dry" & mon >= 8, -1, 0))
		ifelse(is.na(md), NA, paste(year, md, sep="-"))
	}
	## household head
	d1 <- data.frame(
		hhid = r1$HHCODE,
		member = clean_text(r1[["HOUSEHOLD MEMBER"]]),
		hh_size = as.integer(r1[["HOUSEHOLD SIZE"]]),
		sex = unname(c(M="male", F="female")[toupper(r1$SEX)]),
		age = as.numeric(r1$AGE),
		education_years = as.numeric(r1$EDUCATION)
	)
	d1 <- d1[d1$member %in% "head", ]
	# some seasons have a record without data for the members
	d1$hh_size[is.na(d1$age) & d1$hh_size == 1] <- NA
	# age of a child
	d1$age[which(d1$age < 15)] <- NA
	d1 <- d1[order(d1$hhid, is.na(d1$age), is.na(d1$hh_size)), ]
	d1 <- d1[!duplicated(d1$hhid), ]
	d1$is_head <- TRUE
	d1$member <- NULL

	## parcels
	d2 <- data.frame(get_keys(r2),
		use = clean_text(r2$VARIETY),
		irrtype = clean_text(r2$IRRTYPE),
		tenure = clean_text(r2$TENURE),
		previous_crop = clean_text(r2[["CROP PLANTED LAST YEAR"]]),
		farm_date = r2[["DATE PLNTED"]],
		land_rent = apply(cbind(num(r2$LRENTC), num(r2$LRENTKCS)), 1, sum_na)
	)
	d2$land_rent <- d2$land_rent / d2$field_size

	tenure <- c(
		"leaseholder"="leasehold", "owner"="owned", "share tenant"="share tenant"
	)
	d2$land_tenure <- unname(tenure[d2$tenure])
	# leased land with a rent of 0 has an unknown rent, or it is paid in kind
	d2$land_rent[(d2$land_rent %in% 0) & !(d2$land_tenure %in% "owned")] <- NA

	irrigation <- rbind(
		data.frame(irrtype="gravity", irrigated=TRUE, irrigation_source="canal", irrigation_lifting="gravity"),
		data.frame(irrtype="pump from well", irrigated=TRUE, irrigation_source="groundwater", irrigation_lifting="motorized pump"),
		data.frame(irrtype="rainfed", irrigated=FALSE, irrigation_source="none", irrigation_lifting=NA)
	)
	d2 <- merge(d2, irrigation, by="irrtype", all.x=TRUE)
	# code without a meaning
	d2$previous_crop[d2$previous_crop %in% "410"] <- NA

	# land of the household by season
	no_crop <- c("fallow", "nrice", "no dry season rice", "fishpond")
	land <- data.frame(d2[c("hhid", "season")], cropland = d2$field_size,
				cropland_fallow = ifelse(d2$use %in% c("fallow", "no dry season rice"), d2$field_size, 0))
	land <- land[d2$use != "fishpond" | is.na(d2$use), ]
	land <- stats::aggregate(land[c("cropland", "cropland_fallow")], land[c("hhid", "season")], sum)

	d2 <- match_parcels(d2)
	d2 <- d2[!(is.na(d2$use) | (d2$use %in% no_crop)), ]
	d2$crop <- "rice"
	# parts of a parcel that are one record in the Production sheet
	d2 <- d2[!duplicated(d2[c(keys, "crop")]), ]
	d2 <- d2[c(keys, "crop", "use", "irrigated", "irrigation_source", "irrigation_lifting",
			"land_tenure", "land_rent", "previous_crop", "farm_date")]

	## production
	d8 <- data.frame(get_keys(r8),
		name = clean_text(r8$VARIETY),
		yield = num(r8$PRODNKG),
		crop_price = num(r8$PRICE),
		crop_amount_sold = num(r8$SOLDKG),
		crop_amount_consumed = num(r8$HOMEKG),
		crop_amount_seed = num(r8$SEEDKG),
		crop_amount_stored = pmax(0, num(r8$STOREKG))
	)
	# paid with rice for harvesting, threshing and other labour
	d8$crop_amount_labour <- apply(cbind(num(r8$TSHRQTYKG), num(r8$HSHRQTYKG)), 1, sum_na)
	# amounts of 0 are not recorded amounts if a large part of the harvest is not accounted for
	uses <- r8[c("TSHRQTYKG", "HSHRQTYKG", "LEASEQTYKG", "PLSHAREKG", "OTHSHRKG", "SOLDKG", "CDRTKG", "HOMEKG", "SEEDKG", "STOREKG", "OTHER2KG")]
	uses <- rowSums(sapply(uses, num), na.rm=TRUE)
	partial <- uses < (0.75 * d8$yield)
	for (v in c("crop_amount_sold", "crop_amount_consumed", "crop_amount_seed", "crop_amount_stored")) {
		d8[[v]][which(partial & d8[[v]] == 0)] <- NA
	}
	d8 <- d8[!(d8$name %in% no_crop), ]
	d8$yield <- d8$yield / d8$field_size
	d8[which(d8$yield == 0), c("yield", "crop_amount_sold", "crop_amount_consumed", "crop_amount_seed", "crop_amount_stored", "crop_amount_labour")] <- NA
	d8$crop <- "rice"

	d <- merge(d8, d2, by=c(keys, "crop"), all=TRUE)
	d$name <- ifelse(is.na(d$name), d$use, d$name)
	d$use <- NULL
	# standardized names. Other names, such as "?" and "unknown", are not a variety
	varieties <- rbind(
		data.frame(name="bengawan", variety="Bengawan"),
		data.frame(name="binato", variety="Binato"),
		data.frame(name="binicol", variety="Binicol"),
		data.frame(name="c4", variety="C4"),
		data.frame(name="intan", variety="Intan"),
		data.frame(name="intan 112", variety="Intan 112"),
		data.frame(name="intan 58", variety="Intan 58"),
		data.frame(name="intan 60", variety="Intan 60"),
		data.frame(name="intan/malagkit", variety="Intan;Malagkit"),
		data.frame(name="liwliwa", variety="Liwliwa"),
		data.frame(name="malagkit", variety="Malagkit"),
		data.frame(name="malagkit 54", variety="Malagkit 54"),
		data.frame(name="malagkit 92", variety="Malagkit 92"),
		data.frame(name="malagkit iii", variety="Malagkit III"),
		data.frame(name=c("magasa", "mangasa"), variety="Mangasa"),
		data.frame(name="piling baybay", variety="Piling Baybay"),
		data.frame(name=c("ramadia", "raminad"), variety="Raminad"),
		data.frame(name="telan", variety="Telan"),
		data.frame(name="thailand", variety="Thailand"),
		data.frame(name="wagwag", variety="Wagwag")
	)
	d <- merge(d, varieties, by="name", all.x=TRUE)
	d$name <- NULL

	## land preparation
	d3 <- data.frame(get_keys(r3),
		activity = clean_text(r3$ACTIVITY),
		power = r3$POWSOURCE,
		labour_cost = labour_cost(r3, num(ifelse(is.na(r3$WAGE) & is.na(r3$RENTAL), r3$PAYMNT, r3$WAGE))),
		equipment_cost = ifelse(is.na(num(r3$RENTAL)), 0, num(r3$RENTAL))
	)
	# there are also records for hoeing, the cleaning and repair of dikes ("dukit"), and burning of straw
	i <- c("harrowing"="harrowing", "plowing"="ploughing", "rotavating"="rotovating", "hoeing"="hoeing")
	d3$land_prep_method <- unname(i[d3$activity])
	i <- c("1"="animal", "2"="2 wheel tractor", "3"="4 wheel tractor", "4"="4 wheel tractor", "1,2"="2 wheel tractor;animal")
	d3$land_prep_implement <- ifelse(is.na(d3$land_prep_method), NA, i[d3$power])
	# activities are listed for all parcels, also if they were not done
	done <- !is.na(d3$power) & !(d3$power %in% c("0", "nrice", "fallow", "NRICE", "FALLOW"))
	d3$land_prep_method[!done] <- NA
	d3$land_prep_times <- as.integer(!is.na(d3$land_prep_method))
	d3$previous_crop_burnt <- grepl("burning", d3$activity) & (rowSums(get_labour(r3)) > 0)
	d3 <- match_parcels(d3)
	d3$land_prep_cost <- d3$labour_cost / d3$area
	d3$equipment_cost <- d3$equipment_cost / d3$area
	d3 <- merge(agg(d3, c("land_prep_method", "land_prep_implement"), paste_na),
				agg(d3, c("land_prep_times", "land_prep_cost", "equipment_cost"), sum), by=keys) |>
			merge(agg(d3, "previous_crop_burnt", any), by=keys)

	## seedbed, transplanting and weeding
	d4 <- data.frame(get_keys(r4),
		activity = clean_text(r4$ACTIVITY),
		cost = labour_cost(r4, num(r4$WAGE)),
		labour = rowSums(get_labour(r4))
	)
	planted <- grepl("transplanting", d4$activity) & !grepl("transport", d4$activity)
	# for other activities the date can be the number of days after transplanting
	d4$transplanting_date <- get_date(ifelse(planted, r4$DATE, NA), d4$season)
	d4$weeding <- grepl("weeding", d4$activity)
	d4 <- match_parcels(d4)
	# without replanting, for which the payment is often not recorded
	d4$planting_cost <- ifelse(d4$weeding | (d4$activity == "replanting"), 0, d4$cost) / d4$area
	d4plant <- merge(agg(d4, "planting_cost", sum), agg(d4, "transplanting_date", min_na), by=keys)

	## crop care
	d5 <- data.frame(get_keys(r5),
		activity = clean_text(r5$ACTIVTY),
		brand = clean_text(r5$BRAND),
		DAP = NA_integer_,
		timing = ifelse(toupper(r5[["DBT/DAT"]]) %in% "SB", "seedbed", NA),
		cost = num(r5$COST),
		app_cost = labour_cost(r5, num(r5$WAGE)),
		labour = rowSums(get_labour(r5))
	)
	d5 <- match_parcels(d5)
	
	# weeding is in the Crop Establishment and in the Crop Care sheets
	weed <- d4[c(keys, "area", "activity", "weeding", "cost", "labour")]
	x <- d5[c(keys, "area", "activity", "labour")]
	x$cost <- d5$app_cost
	x$weeding <- grepl("weeding", x$activity)
	weed <- rbind(weed, x[names(weed)])
	# weeding is listed for all parcels
	weed$weeding_done <- weed$weeding & (weed$labour > 0)
	weed$weeding_labour <- ifelse(weed$weeding, weed$labour, 0) / weed$area
	weed$weeding_cost <- ifelse(weed$weeding, weed$cost, 0) / weed$area
	weed$weeding_method <- ifelse(!weed$weeding_done, NA, ifelse(grepl("rotary", weed$activity), "rotary weeder", "manual"))
	weed <- merge(agg(weed, "weeding_done", any), agg(weed, c("weeding_labour", "weeding_cost"), sum), by=keys) |>
			merge(agg(weed, "weeding_method", paste_na), by=keys)

	# class and active ingredient of the brands. Rodenticides are not used
	brands <- rbind(
		data.frame(brand=c("24d", "hedonal"), class="herbicide", product="2,4-D"),
		data.frame(brand="sevidol", class="insecticide", product="carbaryl;lindane"),
		data.frame(brand="diazinon", class="insecticide", product="diazinon"),
		data.frame(brand="thiodan", class="insecticide", product="endosulfan"),
		data.frame(brand="endrin", class="insecticide", product="endrin"),
		data.frame(brand="follidol", class="insecticide", product="methyl parathion")
	)
	d5 <- merge(d5, brands, by="brand", all.x=TRUE)
	# the activity if the brand is not known. Insecticides that were used against snails remain molluscicides
	activity <- sub("mollusicide", "molluscicide", sub(" .*", "", d5$activity))
	i <- (activity %in% c("herbicide", "insecticide", "molluscicide")) & (is.na(d5$class) | (activity == "molluscicide" & d5$product %in% "endosulfan"))
	d5$class[i] <- activity[i]
	d5$product[is.na(d5$product)] <- "unknown"
	# applications that were not done
	d5$applied <- !(d5$brand %in% c(NA, "none", "nrice", "fallow")) | (!is.na(d5$cost) & d5$cost > 0)

	d5agg <- unique(d5[keys])
	types <- c("herbicide", "insecticide")
	for (cl in types) {
		x <- d5[d5$applied & (d5$class %in% cl), ]
		v <- paste0(cl, c("_used", "_times", "_product", "_cost", "_app_cost"))
		x[[v[1]]] <- TRUE
		x[[v[2]]] <- 1L
		x[[v[3]]] <- x$product
		x[[v[4]]] <- x$cost / x$area
		x[[v[5]]] <- x$app_cost / x$area
		a <- merge(agg(x, v[2], sum), agg(x, v[3], paste_na), by=keys) |> merge(agg(x, v[1], any), by=keys) |>
				merge(agg(x, v[4:5], sum_na), by=keys)
		d5agg <- merge(d5agg, a, by=keys, all.x=TRUE)
		# parcels with crop care records but no application of this type
		d5agg[[v[1]]][is.na(d5agg[[v[1]]])] <- FALSE
		d5agg[[v[2]]][!d5agg[[v[1]]]] <- 0L
	}

	## fertilizer
	d6 <- data.frame(get_keys(r6),
		brand = clean_text(r6$BRAND),
		DAP = ifelse(grepl("^[0-9]+$", r6$DBTDAT), r6$DBTDAT, NA) |> as.integer(),
		timing = ifelse(toupper(r6$DBTDAT) %in% "SB", "seedbed", ifelse(toupper(r6$DBTDAT) %in% "BASAL", "basal", NA)),
		amount = num(r6$QTYKG),
		fertilizer_cost = num(r6$FERCOST),
		fertilizer_app_cost = labour_cost(r6, num(r6$WAGE))
	)
	d6 <- match_parcels(d6)
	# parcels without fertilizer have a record without a brand
	d6$brand[is.na(d6$brand)] <- "none"
	d6$amount[d6$brand == "none"] <- 0

	# composition (%)
	grades <- rbind(
		data.frame(brand="urea", fertilizer_type="urea", N=46, P2O5=0, K2O=0),
		data.frame(brand=c("nh4 s04", "sulphate"), fertilizer_type="DAS", N=21, P2O5=0, K2O=0),
		data.frame(brand="14-14-14", fertilizer_type="NPK", N=14, P2O5=14, K2O=14),
		data.frame(brand="12-12-12", fertilizer_type="NPK", N=12, P2O5=12, K2O=12),
		data.frame(brand="12-24-12", fertilizer_type="NPK", N=12, P2O5=24, K2O=12),
		data.frame(brand=c("ammophos", "germany", "no name"), fertilizer_type="unknown", N=NA, P2O5=NA, K2O=NA),
		data.frame(brand="none", fertilizer_type="none", N=0, P2O5=0, K2O=0)
	)
	d6 <- merge(d6, grades, by="brand", all.x=TRUE)
	d6$N_fertilizer <- d6$amount * d6$N / 100 / d6$area
	d6$P_fertilizer <- d6$amount * d6$P2O5 / 2.29 / 100 / d6$area
	d6$K_fertilizer <- d6$amount * d6$K2O / 1.2051 / 100 / d6$area
	d6$S_fertilizer <- ifelse(d6$fertilizer_type == "unknown", NA, ifelse(d6$fertilizer_type == "DAS", 0.24 * d6$amount, 0)) / d6$area
	d6$fertilizer_amount <- d6$amount / d6$area
	d6$fertilizer_cost <- d6$fertilizer_cost / d6$area
	d6$fertilizer_app_cost <- d6$fertilizer_app_cost / d6$area
	d6$N_splits <- as.integer(d6$N_fertilizer > 0)
	d6$fertilizer_used <- d6$fertilizer_type != "none"
	v <- c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount")
	d6agg <- merge(agg(d6, c(v, "N_splits", "fertilizer_app_cost"), sum), agg(d6, "fertilizer_cost", sum_na), by=keys) |>
		merge(agg(d6, c("fertilizer_type"), paste_na), by=keys) |>
		merge(agg(d6, c("fertilizer_used"), any), by=keys)
	i <- d6agg$fertilizer_used
	d6agg$fertilizer_type[i] <- gsub("^none;|;none", "", d6agg$fertilizer_type[i])
	d6agg$fertilizer_cost[!i] <- 0

	## harvest
	d7 <- data.frame(get_keys(r7),
		activity = clean_text(r7$ACTIVITY),
		harvest_cost = labour_cost(r7, apply(cbind(num(r7$WAGE), num(r7$WAGECS), num(r7$RENTAL)), 1, sum_na))
	)
	d7$harvest_date <- get_date(ifelse(grepl("harvesting", d7$activity), r7$DATE, NA), d7$season)
	# harvesting and threshing, not hauling, winnowing and drying
	d7 <- d7[grepl("harvesting|threshing", d7$activity), ]
	d7 <- match_parcels(d7)
	d7$harvest_cost <- d7$harvest_cost / d7$area
	d7 <- merge(agg(d7, "harvest_date", min_na), agg(d7, "harvest_cost", sum), by=keys)
	# no record of the payment
	d7$harvest_cost[d7$harvest_cost == 0] <- NA

	## seed
	d9 <- data.frame(get_keys(r9),
		method = clean_text(r9$METHOD),
		seed_rate = num(r9$QTYSEED),
		seed_cost = num(r9$SEEDVAL)
	)
	# not known
	d9[which(d9$seed_rate == 0), c("seed_rate", "seed_cost")] <- NA
	d9$planting_method <- ifelse(d9$method %in% "direct seeding", "direct seeding", "transplanting")
	d9$seedbed_method <- ifelse(d9$method %in% c("dapog", "wetbed", "drybed"), d9$method, NA)
	d9 <- match_parcels(d9)
	d9$seed_rate <- d9$seed_rate / d9$area
	d9$seed_cost <- d9$seed_cost / d9$area
	# 792 kg on 1.5 ha is not possible
	d9[which(d9$seed_rate > 400), c("seed_rate", "seed_cost")] <- NA
	d9 <- merge(agg(d9, c("seed_rate", "seed_cost"), sum_na), agg(d9, c("planting_method", "seedbed_method"), paste_na), by=keys)

	## labour, over all operations
	labour <- lapply(list(r3, r4, r5, r6, r7), \(r) match_parcels(data.frame(get_keys(r), get_labour(r))))
	labour <- do.call(rbind, labour)
	v <- c("plot_labour_hh", "plot_labour_exchange", "plot_labour_hired")
	labour[v] <- labour[v] * labour$field_size / labour$area
	labour <- agg(labour, v, sum)
	labour$plot_labour <- labour$plot_labour_hh + labour$plot_labour_exchange + labour$plot_labour_hired
	labour <- labour[labour$plot_labour > 0, ]

	## combine. The operations are for rice only
	mng <- merge(d3, d4plant, by=keys, all=TRUE) |> merge(weed, by=keys, all=TRUE) |> merge(d5agg, by=keys, all=TRUE) |>
			merge(d6agg, by=keys, all=TRUE) |> merge(d7, by=keys, all=TRUE) |> merge(d9, by=keys, all=TRUE) |>
			merge(labour, by=keys, all=TRUE)
	mng$crop <- "rice"
	d <- merge(d, mng, by=c(keys, "crop"), all.x=TRUE)
	d <- merge(d, land, by=c("hhid", "season"), all.x=TRUE)
	d <- merge(d, d1, by="hhid", all.x=TRUE)

	## dates
	# otherwise use the (approximate) date of the farm characteristics
	i <- is.na(d$transplanting_date) & (d$crop == "rice")
	d$transplanting_date[i] <- get_date(d$farm_date, d$season)[i]
	d$farm_date <- NULL
	d$planting_method[is.na(d$planting_method) & !is.na(d$transplanting_date)] <- "transplanting"
	d$survey_year <- unname(c(wet=1966L, dry=1965L)[d$season])
	# the year of the season if there is no date
	d$planting_date <- ifelse(is.na(d$transplanting_date), as.character(years[d$season]), d$transplanting_date)

	## location
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	# the municipality where the household head worked on the own farm in 2007-08 (doi:10.7910/DVN/26330)
	places <- rbind(
		data.frame(hhid="125", adm2="Santa Rosa"),
		data.frame(hhid=c("309", "313", "316", "511"), adm2="Cabuyao"),
		data.frame(hhid=c("628", "630", "702", "717", "721"), adm2="Calamba")
	)
	d <- merge(d, places, by="hhid", all.x=TRUE)
	# centroids and radius (m) of the municipalities
	geo <- data.frame(
		adm2 = c("Santa Rosa", "Cabuyao", "Calamba", "Bi\u00f1an", "Calauan", "Bay"),
		longitude = c(121.0923, 121.1115, 121.1207, 121.0693, 121.2959, 121.2613),
		latitude = c(14.2722, 14.2393, 14.1874, 14.3089, 14.1325, 14.1443),
		geo_uncertainty = c(7513, 13519, 10716, 7584, 9948, 8422),
		geo_source = "https://github.com/faeldon/philippines-json-maps (PSGC municipality boundaries)"
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	# centroid of the province
	i <- is.na(d$longitude)
	d$longitude[i] <- 121.3251
	d$latitude[i] <- 14.2833
	d$geo_uncertainty[i] <- 37342
	d$geo_source[i] <- "GADM 4.1, adm1"
	d$geo_from_source <- FALSE

	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$is_survey <- TRUE
	d$on_farm <- TRUE
	d$yield_part <- ifelse(d$crop %in% "rice", "grain", NA)
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$currency <- "PHP"

	## separate applications
	x5 <- d5[d5$applied & (d5$class %in% types), c(keys, "DAP", "timing", "class", "product")]
	for (cl in types) {
		x5[[paste0(cl, "_product")]] <- ifelse(x5$class == cl, x5$product, NA)
	}
	x5$class <- x5$product <- NULL
	x6 <- d6[d6$fertilizer_type != "none", c(keys, "DAP", "timing", "fertilizer_type", "N_fertilizer", "P_fertilizer",
				"K_fertilizer", "S_fertilizer", "fertilizer_amount")]
	dlong <- carobiner::bindr(x6, x5)
	dlong <- merge(dlong, d[d$crop == "rice", c(keys, "record_id")], by=keys)
	dlong[keys] <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
