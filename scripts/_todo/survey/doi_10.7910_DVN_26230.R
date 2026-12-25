# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# molluscicide_amount: molluscicide active ingredient (kg/ha)
# rodenticide_amount: rodenticide active ingredient (kg/ha)
# rodenticide_cost: cost of rodenticides (currency/ha)

## NEW VALUES
# season: kuruvai (June to September), thaladi (October to February); rice seasons in Tamil Nadu, India

carob_script <- function(path) {

"
Reaching Toward Optimal Productivity (RTOP) with Socio-economic component

The major objectives of this project are to  a) understand the socioeconomic and technological differences in intensive irrigated rice production system across Asia in order to provide information on the context within which technology adoption (ex. SSNM) takes place,   b) to assess the trends in productivity at the farm level in a large number of intensive irrigated farming systems.
"

issues <- "
	The codebook lists province, district and village, but these are not in the data. Coordinates are for the nine sites.
	The currency is not given. It is assumed to be the local currency, which fits the rice prices.
	The season code 'WD' (Suphan Buri 1998, 9 records) is not in the codebook. It is assumed to be a third crop between the dry and wet season, because five of these farms also have both of these seasons.
	The unit of the pesticide amounts is not in the codebook. The means are the same as those in kg/ha in Moya et al. (2004).
"

notes <- "
	Records of farmers' own management of one rice parcel on about 24 farms per site, for 1 to 11 seasons per farm (1994-1999).
	These are not the experimental plots of the project (site-specific nutrient management).
	All data were already per hectare. field_size is the area of the monitored parcel.
	Yield is the farmers' estimate of production and area, at field moisture (20 to 24% according to Moya et al., 2004; 22% is used).
	The season code has a year. For the wet season in Sukamandi and all dry season and spring crops it is taken as the harvest year.
	For the other crops it is taken as the planting year. Months are not given.
	Early and late rice in Jinhua are 'first' and 'second' season.
	N, P and K are in elemental form according to the codebook.
	Labour is in person-days. plot_labour_hh, plot_labour_hired and plot_labour_exchange are for the whole parcel.
	Permanent workers are included in hired labour. Empty labour fields (mostly irrigation, Nueva Ecija 1995) were counted as 0.
	labour_cost is for hired labour only, including permanent workers.
	The costs per operation (e.g. land_prep_cost, harvest_cost) include hired labour, machine rent, fuel and other costs, such that they overlap with labour_cost and equipment_cost.
	equipment_cost is the rent of machines and animals for all operations.
	The planting method is from Moya et al. (2004), for the sites where it was the same on all farms.
	Impossible values are NA: N above 400 kg/ha (with the P, K and cost of that record), seed rates of 0 or above 500 kg/ha, herbicides or molluscicides above 5 kg/ha, and labour if cleaning and drying or hand weeding is above 200 person-days/ha.
	The data are also used in Welch et al. (2010), doi:10.1073/pnas.1001222107.
	NOT PROCESSED: crabicides, stickers, hormones, foliar nutrients, drainage costs, machine hours.
"

	uri <- "doi:10.7910/DVN/26230"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=1,
		data_organization = "IRRI",
		publication = "Moya et al. (2004). The economics of intensively irrigated rice in Asia. In Increasing Productivity of Intensive Rice Systems Through Site-specific Nutrient Management, pp. 29–58. IRRI.",
		project = "RTOP",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Mega project process data_Pie Moya.xls"]
	r <- carobiner::read.excel(f, sheet="MegaAll")

	# site codes from "Mega data_Pie Moya.doc"
	sites <- data.frame(
		site = c("CL", "PR", "SU", "SB", "AD", "TH", "HA", "JI", "PA"),
		country = c("Vietnam", "Philippines", "Indonesia", "Thailand", "India", "India", "Vietnam", "China", "India"),
		adm1 = c("Cần Thơ", "Nueva Ecija", "Jawa Barat", "Suphan Buri", "Tamil Nadu", "Tamil Nadu", "Hà Nội", "Zhejiang", "Uttarakhand"),
		location = c("Omon", "Maligaya", "Sukamandi", "Suphan Buri", "Aduthurai", "Thanjavur", "Hanoi", "Jinhua", "Pantnagar"),
		latitude = c(10.1097, 15.7161, -6.353, 14.4742, 11.0154, 10.7852, 21.0245, 29.1068, 29.022),
		longitude = c(105.6232, 120.9031, 107.648, 100.1222, 79.4809, 79.1391, 105.8412, 119.6442, 79.490),
		geo_uncertainty = 20000,
		geo_source = c("GeoNames", "GeoNames", "LLM memory", "GeoNames", "GeoNames", "GeoNames", "GeoNames", "GeoNames", "LLM memory"),
		currency = c("VND", "PHP", "IDR", "THB", "INR", "INR", "VND", "CNY", "INR"),
		planting_method = c(NA, NA, "transplanting", "direct seeding", NA, NA, "transplanting", "transplanting", NA)
	)

	seasons <- data.frame(
		code = c("DS", "WS", "WD", "KH", "TH", "KR", "HA ER", "HA LR", "JI ER", "JI LR"),
		season = c("dry", "wet", "third", "kharif", "thaladi", "kuruvai", "spring", "summer", "first", "second")
	)

	fam <- grep("FAMHA$", names(r))
	exc <- grep("EXCHA$", names(r))
	hir <- grep("(HIR|PHL)HA$", names(r))

	d <- data.frame(
		site = r$IDSITE,
		code = substr(r$IDSEASON, 5, 6),
		year = paste0("19", substr(r$IDSEASON, 3, 4)),
		hhid = r$IDHHCODE,
		crop = "rice",
		field_size = r$FSIZE,
		irrigated = TRUE,
		seed_rate = r$SEEDKGHA,
		N_fertilizer = r$NHA,
		P_fertilizer = r$PHA,
		K_fertilizer = r$KHA,
		fertilizer_cost = r$FERCOSHA,
		fertilizer_labour = r$CFFAMHA + r$CFEXCHA + r$CFHIRHA + r$CFPHLHA,
		fertilizer_app_cost = r$CFLBCSHA + r$CFOTCSHA,
		OM_used = r$MANQTYHA > 0 | r$MANCSTHA > 0,
		OM_amount = r$MANQTYHA,
		OM_cost = r$MANCSTHA,
		herbicide_used = r$HERAIHA > 0 | r$HERCSHA > 0,
		herbicide_amount = r$HERAIHA,
		herbicide_cost = r$HERCSHA,
		herbicide_app_cost = r$HELBCSHA + r$HEFUCSHA + r$HEOTCSHA,
		insecticide_used = r$INSAIHA > 0 | r$INSCSHA > 0,
		insecticide_amount = r$INSAIHA,
		insecticide_cost = r$INSCSHA,
		insecticide_app_cost = r$INLBCSHA + r$INFUCSHA + r$INOTCSHA,
		fungicide_used = r$FUNGAIHA > 0 | r$FUNGCSHA > 0,
		fungicide_amount = r$FUNGAIHA,
		fungicide_cost = r$FUNGCSHA,
		fungicide_app_cost = r$FULBCSHA + r$FUOTCSHA,
		molluscicide_used = r$MOLAIHA > 0 | r$MOLCSHA > 0,
		molluscicide_amount = r$MOLAIHA,
		molluscicide_cost = r$MOLCSHA,
		rodenticide_amount = r$RODAIHA,
		rodenticide_cost = r$RODCSHA,
		weeding_labour = r$HWFAMHA + r$HWEXCHA + r$HWHIRHA + r$HWPHLHA,
		weeding_labour_cost = r$HWLBCSHA,
		weeding_cost = r$HWLBCSHA + r$HWOTCSHA,
		irrigation_cost = r$IRRCSHA + r$IRLBCSHA + r$IRRENTHA + r$IRFUCSHA + r$IROTCSHA,
		land_prep_cost = r$LPLBCSHA + r$LPCNCSHA + r$LPRENTHA + r$LPFUCSHA + r$LPOTCSHA,
		planting_cost = r$CELBCSHA + r$CEFUCSHA + r$CEOTCSHA,
		harvest_cost = rowSums(r[, c("HLBCSHA", "HOTCSHA", "RENPEDHA", "THLBCSHA", "THOTCSHA", "RENMECHA", "MEFUCSHA", "HTLBCSHA", "HTOTCSHA", "HTFUCSHA", "HTRNMCHA")]),
		equipment_cost = r$LPRENTHA + r$IRRENTHA + r$DRRENTHA + r$RENPEDHA + r$RENMECHA + r$HTRNMCHA,
		labour = rowSums(r[, c(fam, exc, hir)], na.rm=TRUE),
		labour_cost = rowSums(r[, c(grep("LBCSHA$", names(r)), match(c("HDCLBCHA", "PHLLBCHA"), names(r)))], na.rm=TRUE),
		plot_labour_hh = rowSums(r[, fam], na.rm=TRUE) * r$FSIZE,
		plot_labour_exchange = rowSums(r[, exc], na.rm=TRUE) * r$FSIZE,
		plot_labour_hired = rowSums(r[, hir], na.rm=TRUE) * r$FSIZE,
		yield = r$PRODHA,
		yield_part = "grain",
		yield_moisture = 22,
		crop_price = r$PRICE,
		crop_value = r$PRODVLHA
	)

	# used, but the amount or the cost was not recorded
	for (v in c("OM", "herbicide", "insecticide", "fungicide", "molluscicide", "rodenticide")) {
		amount <- d[[paste0(v, "_amount")]]
		cost <- d[[paste0(v, "_cost")]]
		d[[paste0(v, "_amount")]][which(amount == 0 & cost > 0)] <- NA
		d[[paste0(v, "_cost")]][which(amount > 0 & cost == 0)] <- NA
	}

	# impossible values
	d[d$N_fertilizer > 400, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")] <- NA
	d$seed_rate[d$seed_rate == 0 | d$seed_rate > 500] <- NA
	d$herbicide_amount[which(d$herbicide_amount > 5)] <- NA
	d$molluscicide_amount[which(d$molluscicide_amount > 5)] <- NA
	d$weeding_labour[d$weeding_labour > 200] <- NA
	i <- is.na(d$weeding_labour) | (rowSums(r[, c("HDCFAMHA", "HDCEXCHA", "HDCHIRHA", "HDCPHLHA")], na.rm=TRUE) > 200)
	d[i, c("labour", "plot_labour_hh", "plot_labour_exchange", "plot_labour_hired")] <- NA

	i <- d$code %in% c("ER", "LR")
	d$code[i] <- paste(d$site[i], d$code[i])
	d <- merge(d, seasons, by="code", all.x=TRUE)
	d <- merge(d, sites, by="site", all.x=TRUE)

	i <- d$season %in% c("dry", "spring") | (d$season == "wet" & d$site == "SU")
	d$harvest_date <- ifelse(i, d$year, NA)
	d$planting_date <- ifelse(i, NA, d$year)

	d <- d[order(d$site, d$hhid, d$year, d$season), ]
	d$code <- d$site <- d$year <- NULL

	d$geo_from_source <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
