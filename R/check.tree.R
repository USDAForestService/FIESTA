check.tree <- 
  function(gui, treex, seedx = NULL, estseed = "none", 
           condx = NULL, pltx = NULL, bycond = TRUE, tuniqueid = "PLT_CN",  
           cuniqueid = "PLT_CN", condid = "CONDID", puniqueid = NULL, 
           esttype = "TREE", ratiotype = "PERACRE",
	         estvarn = NULL, estvarn.TPA = TRUE, 
           estvarn.filter = NULL, estvarn.derive = NULL,
           estvarn.name = NULL, esttotn = TRUE, 
           estvard = NULL, 
           estvard.filter = NULL, estvard.derive = NULL,
	         estvard.name = NULL, esttotd = TRUE, 
           bytdom, tdomvar = NULL, tdomvar2 = NULL,
           bydomainlst = NULL,
	         adjtree = FALSE, adjvar = "tadjfac", 
           pltassgn = NULL, adjTPA = 1, metric = FALSE, 
	         ACI = FALSE, woodland = "Y", 
           domclassify = NULL, 
           datsource = "obj",
           dbconn = NULL, schema = NULL,
           pltidsWITHqry = NULL, pcwhereqry = NULL,
           pltidsid = NULL) {

  ###################################################################################
  ### GETS ESTIMATION DATA FROM TREE TABLE
  ###################################################################################
  keepall <- ifelse (esttype == "RATIO" && ratiotype == "PERTREE", TRUE, FALSE)
  #keepall <- FALSE

  ## Set global variables
  tdomvarlstn=tdomtotnm=estunitsd=variable=tsumvard=tdomvarlstd=tdomtotdnm <- NULL  
  
  if (estseed == "only") {
    seedlings <- "only"
  } else if (estseed == "add") {
    seedlings <- "Y"
  } else {
    seedlings <- "N"
  }

  ## Check estvarn.derive
  if (!is.null(estvarn.derive)) {
    if (!all(is.list(estvarn.derive), length(estvarn.derive) == 1, !is.null(names(estvarn.derive)))) {
      message("estvarn.derive must be a named list with one element")
      stop()
    }
    if (!is.null(estvarn)) {
      estvarn <- NULL
    }
  }

  if (bytdom) {
    pivot <- ifelse(esttype == "RATIO", TRUE, FALSE)

    tdomdata <- 
      datSumTreeDom(tree = treex, 
                    seed = seedx, 
                    cond = condx, 
                    plt = pltx, 
                    bycond = bycond,
                    tsumvar = estvarn, 
                    tdomtot = esttotn, 
                    tdomtotnm = estvarn.name, 
                    tfilter = estvarn.filter,
                    tdomvar = tdomvar, 
                    tdomvar2 = tdomvar2, 
                    bydomainlst = bydomainlst,
                    pivot = pivot, 
                    seedlings = seedlings, 
                    woodland = woodland,
                    tderive = estvarn.derive,
                    domclassify = domclassify,
                    pltidsWITHqry = pltidsWITHqry,
                    pcwhereqry = pcwhereqry,
                    pltidsid = pltidsid,
                    datsource = datsource,
                    dbconn = dbconn,
                    datSum_opts = datSum_options(adjtree = adjtree,
                                                 adjvar = adjvar,
                                                 adjTPA = adjTPA,
                                                 TPA = estvarn.TPA,
                                                 metric = metric,
                                                 ACI = ACI,
                                                 keepall = keepall),
                    tabIDs = list(plt = puniqueid),
                    database_opts = database_options(schema = schema))

    if (is.null(tdomdata)) return(NULL)
    tdomdat <- tdomdata$tdomdat
    treeqryn <- tdomdata$treeqry
    domainlst <- tdomdata$domainlst
    tdomainlst <- tdomdata$tdomainlst
    pcdomainlst <- tdomdata$pcdomainlst
    
    tsumvarn <- tdomdata$tsumvarnm
    tdomvarlstn <- tdomdata$tdomlst
    tsumuniqueid <- tdomdata$tsumuniqueid
    classifynmlst <- tdomdata$classifynmlst
    tdomvarnm <- tdomdata$tdomvarnm
    tdomvar2nm <- tdomdata$tdomvar2nm
    tdomtotnm <- tdomdata$tdomtotnm

    # if (!pivot) {
    #   tdomdat <- tdomdat[!is.na(tdomdat[[tdomvar]]),]
    # }

  } else {  

    ## Get summed tree data
    treedata <- 
      datSumTree(tree = treex, 
                 seed = seedx, 
                 cond = condx, 
                 plt = pltx, 
                 bycond = bycond, 
                 tsumvarlst = estvarn, 
                 tsumvarnmlst = estvarn.name, 
                 tfilter = estvarn.filter,
                 bydomainlst = bydomainlst,
                 seedlings = seedlings, 
                 woodland = woodland,
                 tderive = estvarn.derive,
                 domclassify = domclassify,
                 pltidsWITHqry = pltidsWITHqry,
                 pltidsid = pltidsid,
                 pcwhereqry = pcwhereqry,
                 datsource = datsource,
                 dbconn = dbconn,
                 datSum_opts = datSum_options(adjtree = adjtree,
                                              adjvar = adjvar,
                                              adjTPA = adjTPA,
                                              TPA = estvarn.TPA,
                                              metric = metric,
                                              ACI = ACI,
                                              keepall = keepall),
                 tabIDs = list(plt = puniqueid),
                 database_opts = database_options(schema = schema))

    if (is.null(treedata)) return(NULL)
    tdomdat <- treedata$treedat
    tsumvarn <- treedata$sumvars
    treeqryn <- treedata$treeqry
    classifynmlst <- treedata$classifynmlst
    tdomainlst <- treedata$tdomainlst
    pcdomainlst <- treedata$pcdomainlst
    tsumuniqueid <- treedata$tsumuniqueid
  }

  ## Units of the estimation variable. Weight variables are stored in pounds,
  ## but datSumTree() converts them to tons (metric tons if metric = TRUE).
  unitcol <- ifelse (metric, "METRICUNITS", "UNITS")
  vars2convert <- ref_units$VARIABLE[which(ref_units$kg2tons == "Y")]
  estunitsn <- ref_units[ref_units$VARIABLE == estvarn, unitcol]
  if (estvarn %in% vars2convert) {
    estunitsn <- ifelse (metric, "metric tons", "tons")
  }
  
  
  ## Set as data.table with key as tsumuniqueid
  tdomdat <- data.table(tdomdat)
  setkeyv(tdomdat, tsumuniqueid)
  
  #############################################################################
  ### GET ESTIMATION DATA (& TREE DOMAIN DATA) FROM TREE TABLE AND
  ### AGGREGATE TO CONDITION (DENOMINATOR)
  #############################################################################

  if (ratiotype == "PERTREE") {

    ## Check estvarn.derive
    if (!is.null(estvard.derive)) {
      if (!all(is.list(estvard.derive), length(estvard.derive) == 1, !is.null(names(estvard.derive)))) {
        message("estvarn.derive must be a named list with one element")
        stop()
      }
      if (!is.null(estvard)) {
        estvard <- NULL
      }
    }
    
    ###########################################################################
    ### GETS ESTIMATION DATA (DENOMINATOR)
    ###########################################################################

    ### GET TREE DATA (& TREE DOMAIN DATA) AGGREGATED TO CONDITION (DENOMINATOR)
    ############################################################################
    if (bytdom) {
      pivot <- ifelse(esttype == "RATIO", TRUE, FALSE)
      tdomdata <- 
        datSumTreeDom(tree = treex, 
                      seed = seedx, 
                      cond = condx, 
                      plt = pltx, 
                      bycond = bycond,
                      tsumvar = estvarn, 
                      tdomtot = esttotd, 
                      tdomtotnm = estvard.name, 
                      tfilter = estvard.filter,
                      tdomvar = tdomvar, 
                      tdomvar2 = tdomvar2, 
                      bydomainlst = bydomainlst,
                      pivot = pivot, 
                      seedlings = seedlings, 
                      woodland = woodland,
                      tderive = estvard.derive,
                      domclassify = domclassify,
                      datsource = datsource,
                      dbconn = dbconn, 
                      pltidsWITHqry = pltidsWITHqry,
                      pcwhereqry = pcwhereqry,
                      datSum_opts = datSum_options(adjtree = adjtree,
                                                   adjvar = adjvar,
                                                   adjTPA = adjTPA,
                                                   TPA = estvarn.TPA,
                                                   metric = metric,
                                                   ACI = ACI,
                                                   keepall = keepall),
                      tabIDs = list(plt = puniqueid),
                      database_opts = database_options(schema = schema))
      
      if (is.null(tdomdata)) {
        message("invalid denominator... returning null")
        return(NULL)
      }
      tdomdatd <- data.table(tdomdata$tdomdat)
      treeqryd <- tdomdata$treeqry
      tsumvard <- tdomdata$tsumvarnm
      tdomvarlstd <- tdomdata$tdomlst
      tdomtotdnm <- tdomdata$tdomtotnm
      tsumuniqueid <- tdomdata$tsumuniqueid

      ## Set as data.table with key as tsumuniqueid
      tdomdatd <- data.table(tdomdatd)
      setkeyv(tdomdatd, tsumuniqueid)
      
      # if (!pivot) {
      #   tdomdatd <- tdomdatd[!is.na(tdomdatd[[tdomvar]]),]
      # }
      tdombadlst <- tdomvarlstn[which(!tdomvarlstn %in% tdomvarlstd)]
      if (length(tdombadlst) > 0) {
        warning("there are more tree domains in the numerator than in the denominator")
      }
      
      ## Change names in denominator
      names(tdomdatd)[names(tdomdatd) %in% tdomvarlstd] <- paste(tdomvarlstd, "d", sep=".")
      names(tdomdatd)[names(tdomdatd) == tsumvard] <- paste(tsumvard, "d", sep=".")
      tsumvard <- paste(tsumvard, "d", sep=".")
      tdomvarlstd <- paste(tdomvarlstd, "d", sep=".")

    } else {

      ## Get summed tree data
      treedata <- 
        datSumTree(tree = treex, 
                   seed = seedx, 
                   cond = condx, 
                   plt = pltx, 
                   bycond = bycond, 
                   tsumvarlst = estvard, 
                   tsumvarnmlst = estvard.name, 
                   tfilter = estvard.filter,
                   bydomainlst = bydomainlst,
                   seedlings = seedlings, 
                   woodland = woodland,
                   tderive = estvard.derive,
                   domclassify = domclassify,
                   datsource = datsource,
                   dbconn = dbconn, 
                   pltidsWITHqry = pltidsWITHqry,
                   pcwhereqry = pcwhereqry,
                   datSum_opts = datSum_options(adjtree = adjtree,
                                                adjvar = adjvar,
                                                adjTPA = adjTPA,
                                                TPA = estvarn.TPA,
                                                metric = metric,
                                                ACI = ACI,
                                                keepall = keepall),
                   tabIDs = list(plt = puniqueid),
                   database_opts = database_options(schema = schema))
      if (is.null(treedata)) {
        message("invalid denominator... returning null")
        return(NULL)
      }
      tdomdatd <- treedata$treedat
      tsumvard <- treedata$sumvars
      treeqryd <- treedata$treeqry
      tsumuniqueid <- treedata$tsumuniqueid
      
      ## Set as data.table with key as tsumuniqueid
      tdomdatd <- data.table(tdomdatd)
      setkeyv(tdomdatd, tsumuniqueid)
  
      
      names(tdomdatd)[names(tdomdatd) == tsumvard] <- paste(tsumvard, "d", sep=".")
      tsumvard <- paste(tsumvard, "d", sep=".")
      tdomvarlstd <- NULL
    }
    
    ## Merge table with denominator to table with numerator
    tdomdat <- merge(tdomdat[, c(tsumuniqueid, bydomainlst, tsumvarn), with = FALSE], 
                     tdomdatd[, c(tsumuniqueid, bydomainlst, tsumvard), with = FALSE], 
                     by = c(tsumuniqueid, bydomainlst))
    setkeyv(tdomdat, tsumuniqueid)
    
    unitcol <- ifelse (metric, "METRICUNITS", "UNITS")
    estunitsd <- ref_units[ref_units$VARIABLE == estvard, unitcol]
    if (estvard %in% vars2convert) {
      estunitsd <- ifelse (metric, "metric tons", "tons")
    }
  }
  
  ## change key to tuniqueid, to merge with pltassgnx in estimation
  setkeyv(tdomdat, tuniqueid)

  
  if (esttype == "RATIO") {
    
    tdomvard <- tdomvar
    if (seedlings == "Y" && length(tsumvard) > 1) {
      tsumvard <- tsumvard[length(tsumvard)]
    }
    treedat <- list(tdomdat = tdomdat,
                    tsumuniqueid = tsumuniqueid,
                    estvarn = estvarn, 
                    estvarn.name = tsumvarn,
		                estvarn.filter = estvarn.filter, 
		                tdomvarlstn = tdomvarlstn, 
		                tdomtotnm = tdomtotnm,
		                estvard = estvard,
 		                estvard.name = tdomvard, 
		                estvard.filter = estvard.filter, 
		                tdomvarlstd = tdomvarlstd,
		                tdomtotdnm = tdomtotdnm,
		                estunitsn = estunitsn, 
		                estunitsd = estunitsd,
		                tdomainlst = tdomainlst,
		                pcdomainlst = pcdomainlst)
    
    if (ratiotype == "PERTREE") {
      treedat$tdomdatd <- tdomdatd
      treedat$estvard <- estvard
      treedat$estvard.name <- tsumvard
      treedat$estvard.filter <- estvard.filter
      treedat$treeqryd <- treeqryd
    }
    
  } else {
    
    if (seedlings == "Y" && length(tsumvarn) > 1) {
      tsumvarn <- tsumvarn[length(tsumvarn)]
    }
    
    treedat <- list(tdomdat = tdomdat, 
                    tsumuniqueid = tsumuniqueid,
                    estvar = estvarn, 
                    estvar.name = tsumvarn,
		                estvar.filter = estvarn.filter, 
		                tdomvarlst = tdomvarlstn, 
		                estunits = estunitsn,
		                tdomainlst = tdomainlst,
		                pcdomainlst = pcdomainlst)
  }
  
  if (!is.null(classifynmlst)) {
    treedat$classifynmlst <- classifynmlst
  }
  treedat$treeqryn <- treeqryn
  
  if (ratiotype == "PERTREE") {
    treedat$treeqryd <- treeqryd
  }
  return(treedat)
}

