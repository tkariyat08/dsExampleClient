## Clent side function 
#' Plot a geographic heatmap
#'
#' @param x ...
#' @param y ...
#' @param type ...
#' @param do.checks ...
#' @param names_region ...
#' @param shapefile ...
#' @param datasources ...
#' @importFrom grDevices colorRampPalette
#' @export



ds.geoheatmapPlot <- function(x=NULL, y=NULL, type='combine', do.checks=FALSE, 
                              names_region = "Liverpool", shapefile = NULL, 
                              datasources=NULL){
  
  # look for DS connections
  # look for DS connections
  if(is.null(datasources)){
    datasources <- datashield.connections_find()
  }

  # ensure datasources is a list of DSConnection-class
  if(!(is.list(datasources) && all(unlist(lapply(datasources, function(d) {methods::is(d,"DSConnection")}))))){
    stop("The 'datasources' were expected to be a list of DSConnection-class objects", call.=FALSE)
  }
  
  if(is.null(x)){
    stop("Please provide the name of the input vector!", call.=FALSE)
  }
  
  if(is.null(y)){
    stop("Please provide the name of the input vector!", call.=FALSE)
  }
  
  if(do.checks){
    
    # check if the input objects are defined in all the studies
    isDefined(datasources, x)
    isDefined(datasources, y)
    
    # call the internal function that checks the input object is of the same class in all studies.
    typ1 <- checkClass(datasources, x)
    typ2 <- checkClass(datasources, y)
  }
  
  # names of the studies
  stdnames <- names(datasources)
  
  # # variable names
   xvarname <- xnames$elements
   yvarname <- ynames$elements
  
  
  # call the server side function that calculates mean and standard deviation
  # by group in each study

  calltext <- paste0("MeanSdGpDS(", x, ",", y, ")")
  output <- DSI::datashield.aggregate(datasources, as.symbol(calltext))
  

  # Work around : introducing output of server side directly
  # output$UPRN <- UPRN
  #

  numsources <- length(output)

  all.tables.valid<-1

  for(i in 1:numsources){
    if(unlist(output[[i]]$Table_valid==FALSE)) all.tables.valid <- all.tables.valid-1
  }

  if(all.tables.valid<1){
    warning.message<-"At least 1 cell count is 1-nfilter, please regroup"
    return(warning.message)
  }

  if(all.tables.valid==1){
    # COMBINE OR BOTH
    if(type!="split"){
      numsources <- length(output)
      mean.matrix <- NULL
      sd.matrix <- NULL
      n.matrix <- NULL
      Nvalid <- 0
      Nmissing <- 0
      Ntotal <- 0

      for(j in 1:numsources){
        mean.matrix <- rbind(mean.matrix,as.numeric(unlist(output[[j]][2])))
        sd.matrix <- rbind(sd.matrix,as.numeric(unlist(output[[j]][3])))
        n.matrix <- rbind(n.matrix,as.numeric(unlist(output[[j]][4])))
        Nvalid <- Nvalid+as.numeric(unlist(output[[j]][5]))
        Nmissing <- Nmissing+as.numeric(unlist(output[[j]][6]))
        Ntotal <- Ntotal+as.numeric(unlist(output[[j]][7]))
      }
      var.matrix <- sd.matrix^2

      nsum.vector <- rep(1,numsources)
      # Calculate weighted means across studies in each group
      mean.gp <- (diag(t(mean.matrix)%*%n.matrix))/(t(n.matrix)%*%nsum.vector)

      # Calculate weighted SDs across studies in each group
      var.gp <- (diag(t(var.matrix)%*%n.matrix))/(t(n.matrix)%*%nsum.vector)
      SD.gp <- sqrt(var.gp)
      N.gp <- (t(n.matrix) %*% nsum.vector)
      SEM.gp <- SD.gp/sqrt(N.gp)

      # create names
      names.gp <- rep(NA,length(mean.gp))
      #names.gp <- names(output$UPRN$Mean_gp)

      for(k in 1:length(mean.gp)){
        #names.gp[k] <- paste0(yvarname,"_",k)
        names.gp[k] <- names(output[[names(datasources[1])]]$Mean_gp)[k]
      }
      dimnames(mean.gp) <- c(list(names.gp),list("Mean_gp"))
      dimnames(SD.gp) <- c(list(names.gp),list("SD_gp"))
      dimnames(N.gp) <- c(list(names.gp),list("Nvalid_gp"))
      dimnames(SEM.gp) <- c(list(names.gp),list("SEM_gp"))

    }

    # SPLIT OR BOTH
    if(type!="combine"){
      numsources <- length(output)
      mean.matrix <- NULL
      sd.matrix <- NULL
      n.matrix <- NULL
      Nvalid <- 0
      Nmissing <- 0
      Ntotal <- 0

      for(j in 1:numsources){
        mean.matrix <- rbind(mean.matrix,as.numeric(unlist(output[[j]][2])))
        sd.matrix <- rbind(sd.matrix,as.numeric(unlist(output[[j]][3])))
        n.matrix <- rbind(n.matrix,as.numeric(unlist(output[[j]][4])))
        Nvalid <- Nvalid+as.numeric(unlist(output[[j]][5]))
        Nmissing <- Nmissing+as.numeric(unlist(output[[j]][6]))
        Ntotal <- Ntotal+as.numeric(unlist(output[[j]][7]))
      }
      var.matrix <- sd.matrix^2

      mean.gp.study <- t(mean.matrix)
      SD.gp.study <- t(sd.matrix)
      N.gp.study <- t(n.matrix)
      SEM.gp.study <- SD.gp.study/sqrt(N.gp.study)

      # create names
      names.gp <- rep(NA,dim(mean.gp.study)[1])

      for(k in 1:dim(mean.gp.study)[1]){
        names.gp[k] <- paste0(yvarname,"_",k)
      }

      names.study <- names(datasources)

      dimnames(mean.gp.study) <- c(list(names.gp),list(names.study))
      dimnames(SD.gp.study) <- c(list(names.gp),list(names.study))
      dimnames(N.gp.study) <- c(list(names.gp),list(names.study))
      dimnames(SEM.gp.study) <- c(list(names.gp),list(names.study))
    }

    if(type=="combine"){
      result <- list(mean.gp,SD.gp,N.gp,SEM.gp,Nvalid,Nmissing,Ntotal)
      names(result) <- list("Mean_gp","StDev_gp","Nvalid_gp","SEM_gp","Total_Nvalid","Total_Nmissing","Total_Ntotal")
      #return(result)
    }

    if(type=="split"){
      result <- list(mean.gp.study,SD.gp.study,N.gp.study,SEM.gp.study,Nvalid,Nmissing,Ntotal)
      names(result) <- list("Mean_gp_study","StDev_gp_study","Nvalid_gp_study","SEM_gp_study","Total_Nvalid","Total_Nmissing","Total_Ntotal")
      #return(result)
    }

    if(type!="combine" & type!="split"){
      mean.gp.study <- cbind(mean.gp.study,mean.gp)
      SD.gp.study <- cbind(SD.gp.study,SD.gp)
      N.gp.study <- cbind(N.gp.study,N.gp)
      SEM.gp.study <- cbind(SEM.gp.study,SEM.gp)
      dimnames(mean.gp.study) <- c(list(names.gp),list(c(names.study,"COMBINE")))
      dimnames(SD.gp.study) <- c(list(names.gp),list(c(names.study,"COMBINE")))
      dimnames(N.gp.study) <- c(list(names.gp),list(c(names.study,"COMBINE")))
      dimnames(SEM.gp.study) <- c(list(names.gp),list(c(names.study,"COMBINE")))
      result <- list(mean.gp.study,SD.gp.study,N.gp.study,SEM.gp.study,Nvalid,Nmissing,Ntotal)
      names(result) <- list("Mean_gp_study","StDev_gp_study","Nvalid_gp_study","SEM_gp_study","Total_Nvalid","Total_Nmissing","Total_Ntotal")
      #return(result)
    }
  }


    shape_sf <- boundr::bounds(
      "lsoa",
      within_level = "lad",
      within_names = names_region,
      lookup_year = 2011, # can be either 2011 or 2021
      opts = boundr::boundr_options(resolution = "BFC")
    ) |> dplyr::select(lsoa11cd, geometry)


  res_data <- data.frame(lsoa11cd = rownames(result$Mean_gp),
                         Mean_gp = as.numeric(result$Mean_gp))


  res <- dplyr::left_join(
    res_data, shape_sf, 
    by = "lsoa11cd") |> 
    sf::st_as_sf()

  # Plotting
  
  fill_lab <- gsub("_", " ", sub(".*\\$", "", x))

  ggplot2::ggplot(res) +
    geom_sf(aes(fill = Mean_gp)) +
    scale_fill_gradientn(
      colours = colorRampPalette(c(
        "#440154",
        "#414487",
        "#2A788E",
        "#22A884",
        "#7AD151",
        "#FDE725"
      ))(100),
      na.value = "grey90"
    ) +
    labs(fill = fill_lab) +
    theme_minimal()
}

