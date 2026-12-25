# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# variety_mixture: TRUE if two varieties were inter-planted in the same field and harvested separately
# companion_variety: the other variety in the mixture
# adopter_group: "old adopter" (mostly from 1999), "new adopter" (from 2000) or "non-adopter"
# adoption_period: "before" or "after" the adoption of variety mixtures ("before" for the non-adopters)
# fertilizer_times: number of fertilizer applications

carob_script <- function(path) {

"
Genetic Diversity for Sustainable Rice Blast Management in China: Adoption and Impact

To analyze the effects of genetic diversity on rice blast management and to determine the socio-economics of using genetic diversity, rice inter-planting, in this case, in explaining the adoption and impact on farmers' pest management, productivity and income.
"

issues <- "
	The villages (13), counties (5) and prefectures (2) are only coded; the coordinates are the centroid of Yunnan.
	The year of 'before' is unclear: 59 of the 100 adopters harvested that crop after the date they first used mixtures.
	Glutinous rice of adopters yielded only 0.3 to 0.9 t/ha 'before', and 1.9 to 6.3 t/ha for non-adopters; perhaps already mixed.
	Two hybrid rice yields (58 and 60 kg/mu; households 74 and 36) are probably 10 times too low; kept as reported.
	The year of the 'after' season, and its area, are not given.
	Household 16 had 1.3 mu of glutinous rice on 0.8 mu of rice land.
"

notes <- "
	Survey of 130 rice farmers: 50 old adopters, 50 new adopters and 30 non-adopters of variety mixtures to manage blast.
	In a mixture, rows of tall glutinous rice are planted between rows of hybrid rice, and harvested separately.
	There is one record per household, period and type of rice (variety_type).
	Yields and seed rates in mixtures are per ha of the mixed field; add the two records to get the yield of the field.
	Area, yield, seed rate and cost were per mu (1/15 ha).
	Fertilizer, pesticide and herbicide use and costs, and labour, are for all rice of the household and the same for both types.
	insecticide_times and fungicide_times include applications of both together; their cost is only in biocide_cost.
	labour is in person-days for all operations / rice area; it could only be computed for adopters 'before'.
	Labour above 600 person-days/ha was set to NA (typing errors).
	crop_price is the normal price in the sheet 'Others' (adopters only), in which households 51 to 100 are numbered 1 to 50.
	Planting dates more than 300 days before harvest were removed, and both dates if the harvest was within 45 days or before planting.
	Spelling of variety names was harmonized. Dates seem to be of sowing for some households and of transplanting for others.
	A hybrid 'Hongkenuo' (glutinous) in two mixtures was removed.
	NOT PROCESSED: wages, food for workers, family members, reasons for the choice of varieties, and perceptions of changes.
"

	uri <- "doi:10.7910/DVN/25837"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=6, minor=1,
		data_organization = "IRRI",
		publication = "doi:10.18174/122082",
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

	f <- ff[basename(ff) == "Dataset.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Before", skip=2)
	r2 <- carobiner::read.excel(f, sheet="After", skip=2)
	r3 <- carobiner::read.excel(f, sheet="demo char & income", skip=1)
	r4 <- carobiner::read.excel(f, sheet="Others", skip=1)

	# legend below the data
	r1 <- r1[r1$RESCODE %in% c("1", "2", "3"), ]
	r4$RESPNO <- r4$RESPNO + rep(c(0, 50), each=50)

	mu <- 1/15

	## labour for all operations, by operator, spouse, children, hired and exchange
	r1$HTEX[r1$HTEX == "."] <- NA
	r1$HTEX <- as.numeric(r1$HTEX)
	ops <- c("SB", "LP", "TP", "FE", "PE", "HW", "HB", "HR", "TR", "HT")
	who <- c("OP", "SP", "CH", "HI", "EX")
	days <- sapply(ops, function(p) rowSums(r1[paste0(p, who)], na.rm=TRUE)) / (r1$AREAR * mu)

	## before
	b <- data.frame(
		hhid = as.character(r1$RESPNO),
		adoption_period = "before",
		variety_mixture = FALSE,
		farmland = r1$FSIZE * mu,
		labour = rowSums(days),
		weeding_labour = days[, "HW"] + days[, "HB"],
		fertilizer_labour = days[, "FE"],
		fertilizer_times = as.integer(r1$NFEAPPL),
		fertilizer_cost = r1$FERTCPM / mu,
		n_ins = r1$NINSAPP,
		n_fun = r1$NFUNAP,
		n_both = r1$NINSFUN,
		insecticide_cost = r1$INSCPM / mu,
		fungicide_cost = r1$FUNCPM / mu,
		both_cost = r1$INFUNCP / mu,
		herbicide_times = r1$NHBAPP,
		herbicide_cost = r1$HBCPM / mu,
		harvest_method = "manual"
	)
	b1 <- data.frame(b,
		variety_type = "glutinous",
		variety = r1$VARGR,
		field_size = r1$ARGR * mu,
		planting_date = as.Date(r1$PLTGR),
		harvest_date = as.Date(r1$HARGR),
		yield = r1$YLDGR / mu,
		seed_rate = r1$RATEGR / mu,
		seed_price = r1$PRICEGR
	)
	b2 <- data.frame(b,
		variety_type = "hybrid",
		variety = r1$VARHR,
		field_size = r1$ARHR * mu,
		planting_date = as.Date(r1$PLTHR),
		harvest_date = as.Date(r1$HARHR),
		yield = r1$YLDHR / mu,
		seed_rate = r1$RATEHR / mu,
		seed_price = r1$PRICEHR
	)

	## after
	a <- data.frame(
		hhid = as.character(r2$RESPNO),
		adoption_period = "after",
		variety_mixture = TRUE,
		fertilizer_times = as.integer(r2$NFEAPPL),
		fertilizer_cost = r2$FERTCPM / mu,
		n_ins = r2$NINSAPP,
		n_fun = r2$NFUNAPP,
		n_both = r2$NINSFUN,
		insecticide_cost = r2$INSCPM / mu,
		fungicide_cost = r2$FUNCPM / mu,
		both_cost = r2$INSFUNCP / mu,
		herbicide_times = r2$NHBAPP,
		herbicide_cost = r2$HBCPM / mu,
		harvest_method = "manual"
	)
	a1 <- data.frame(a,
		variety_type = "glutinous",
		variety = r2$VARGR,
		yield = r2$YLDGR / mu,
		seed_rate = r2$RATEGR / mu,
		seed_price = r2$PRICEGR
	)
	a2 <- data.frame(a,
		variety_type = "hybrid",
		variety = r2$VARHR,
		yield = r2$YLDHR / mu,
		seed_rate = r2$RATEHR / mu,
		seed_price = r2$PRICEHR
	)

	d <- carobiner::bindr(b1, b2, a1, a2)
	# type of rice not grown
	d <- d[!(is.na(d$variety) & is.na(d$yield)), ]

	## varieties
	v <- gsub(" ", "", tolower(d$variety))
	v <- gsub("^shan[a-z]*63$", "shanyou63", v)
	v <- gsub("yuo", "you", v)
	v <- gsub("siyoy", "siyou", v)
	v <- gsub("guice", "guichao", v)
	v <- gsub("^duoxino$", "duoxi", v)
	v <- gsub("^huangkenou$", "huangkenuo", v)
	v <- gsub("^zajianuo$", "zajiaonuo", v)
	v <- gsub("([a-z])([0-9])", "\\1 \\2", v)
	d$variety <- carobiner::fix_name(v, "title")
	d$variety[(d$variety_type == "hybrid") & (d$variety == "Hongkenuo")] <- NA

	m <- d[d$variety_mixture, c("hhid", "variety_type", "variety")]
	m$variety_type <- ifelse(m$variety_type == "hybrid", "glutinous", "hybrid")
	names(m)[3] <- "companion_variety"
	m$variety_mixture <- TRUE
	d <- merge(d, m, by=c("hhid", "variety_mixture", "variety_type"), all.x=TRUE)

	## pesticides
	# household 73 has cost and number of applications in the wrong columns
	i <- (d$n_fun > 20) %in% TRUE
	d$n_ins[i] <- d$n_fun[i] <- d$n_both[i] <- NA
	n <- cbind(d$n_ins, d$n_fun, d$n_both)
	some <- rowSums(!is.na(n)) > 0
	n[is.na(n)] <- 0
	d$insecticide_times <- as.integer(ifelse(some, n[,1] + n[,3], NA))
	d$fungicide_times <- as.integer(ifelse(some, n[,2] + n[,3], NA))
	d$insecticide_used <- d$insecticide_times > 0
	d$fungicide_used <- d$fungicide_times > 0
	cost <- d[c("insecticide_cost", "fungicide_cost", "both_cost")]
	d$biocide_cost <- ifelse(rowSums(!is.na(cost)) > 0, rowSums(cost, na.rm=TRUE), NA)
	# costs of separate products are not complete if there also was a combined application
	i <- !is.na(d$both_cost)
	d$insecticide_cost[i] <- d$fungicide_cost[i] <- NA

	d$herbicide_times[d$herbicide_times > 10] <- NA
	d$herbicide_times <- as.integer(d$herbicide_times)
	d$herbicide_used <- (d$herbicide_times > 0) | (d$herbicide_cost > 0) %in% TRUE

	d$weeding_labour[d$labour > 600] <- NA
	d$fertilizer_labour[d$labour > 600] <- NA
	d$labour[d$labour > 600] <- NA
	d$seed_price[d$seed_price == 0] <- NA
	d$seed_cost <- d$seed_rate * d$seed_price

	## dates
	n <- as.numeric(d$harvest_date - d$planting_date)
	d$harvest_date[n < 45] <- NA
	d$planting_date[(n < 45) | (n > 300)] <- NA
	d$planting_date <- as.character(d$planting_date)
	d$harvest_date <- as.character(d$harvest_date)

	## price of rice
	p <- data.frame(
		hhid = rep(as.character(r4$RESPNO), 4),
		adoption_period = rep(c("before", "after"), each=2 * nrow(r4)),
		variety_type = rep(rep(c("glutinous", "hybrid"), each=nrow(r4)), 2),
		crop_price = c(r4$BefGRNO, r4$BefHRNO, r4$AftGRNO, r4$AftHRNO)
	)
	# typing error (16 RMB/kg)
	p$crop_price[p$crop_price > 10] <- NA
	d <- merge(d, p, by=c("hhid", "adoption_period", "variety_type"), all.x=TRUE)

	## household
	h <- data.frame(
		hhid = as.character(r3$RESPNO),
		adopter_group = c("old adopter", "new adopter", "non-adopter")[r3$RESCODE],
		location = paste0("county ", r3$COUNTY, ", village ", r3$VILLAGE),
		sex = c("male", "female")[r3$OPSEX],
		age = r3$OPAGE,
		education_years = r3$OPEDU,
		farming_experience = r3$YRFARM,
		hh_size = as.integer(r3$HHSIZE),
		hh_income = r3$TOTAL
	)
	d <- merge(d, h, by="hhid", all.x=TRUE)

	d$country <- "China"
	d$adm1 <- "Yunnan"
	d$longitude <- 101.4898
	d$latitude <- 24.9757
	d$geo_uncertainty <- 530636
	d$geo_source <- "GADM 4.1, adm1"
	d$geo_from_source <- FALSE

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$planting_method <- "transplanting"
	d$currency <- "CNY"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$n_ins <- d$n_fun <- d$n_both <- d$both_cost <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
