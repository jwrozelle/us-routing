#' Parallel Distance Calculation for sf Objects
#'
#' This function calculates pairwise distances between geometries in an `sf` object using parallel processing to improve performance.
#'
#' @param sf_object An `sf` object containing the geometries for which pairwise distances are to be calculated.
#' @param n_cores The number of CPU cores to use for parallel processing. Default is `detectCores() - 1`.
#'
#' @return A matrix of distances between the geometries in the `sf` object.
#'
#' @examples
#' \dontrun{
#' library(sf)
#' # Example sf object
#' sf_object <- st_as_sf(data.frame(
#'   id = 1:5,
#'   geometry = st_sfc(
#'     st_point(c(0, 0)),
#'     st_point(c(1, 1)),
#'     st_point(c(2, 2)),
#'     st_point(c(3, 3)),
#'     st_point(c(4, 4))
#'   )
#' ))
#'
#' # Calculate distances in parallel
#' dist_matrix <- parallel_st_distance(sf_object)
#' print(dist_matrix)
#' }
#'
#' @import parallel
#' @import sf
#' @export

parallel_st_distance2 <- function(
    x, 
    y = NULL, 
    geodesic = T,
    n_cores = parallel::detectCores() - 1, 
    x.ID = NULL, 
    y.ID = NULL, 
    uniquePairs = F,
    y.chunks = NULL, 
    tmpDir = NULL,
    outDir = NULL,
    outName = NULL,
    ramSave = TRUE,
    outStyle = "long",
    maxDist = NULL,
    deleteTemp = F) {
  require(parallel)
  require(sf)
  require(data.table)
  require(dplyr)
  
  time0 <- Sys.time()
  
  setDTthreads(n_cores)
  
  if (!is.null(outDir)) {
    if (!dir.exists(outDir)) {
      stop(paste0("Directory ", outDir, " does not exist."))  
    }
  }
  
  if (!is.null(outDir) & is.null(outName)) {
    outName <- "distMatrix.csv"
    cat(paste0("\nOutput file name has been set to ", outName, "\n"))
  }
  
  if (!is.null(outDir)) {
    if (substring(outName, nchar(outName) - 3, nchar(outName)) != ".csv") {
      stop("outName must end in .csv") 
    }
  }
  

  
  
  if (is.null(tmpDir) & ramSave) {
    tmpDir <- tempdir()
    cat(paste0("\n\nTemporary directory of distance matrix chunks saved at: ", tmpDir, ".\n"))
  }
  
  if (!dir.exists(tmpDir)) {
    stop(paste0("Directory ", tmpDir, " does not exist."))
  }
  
  tmpDir <- file.path(tmpDir, "matrixChunks")
  if (!dir.exists(tmpDir)) {
    dir.create(tmpDir)
  }
  
  # x <- pharmacyLoc.sf[1:1000,]
  # x.ID <- locationID
  # y.chunks <- 24
  # n_cores <- 12
  
  # tmpDir <- "C:/Users/jwrozelle/AppData/Local/Temp/RtmpOIPFHh"
  
  # # if there is no y specified, duplicate x
  # if (is.null(y)) {
  #   squareMatrix <- TRUE
  #   y <- x
  #   y.ID <- paste0(x.ID)
  # } else {
  #   squareMatrix <- FALSE
  # }

  ### Throw an error if there's missingness
  if (is.null(x.ID) || !(x.ID %in% names(x))) {
  stop("x.ID must be specified and must match a column name in `x`.")
}
if (is.null(y)) {
  y <- x
  y.ID <- x.ID
  squareMatrix <- TRUE
} else {
  squareMatrix <- FALSE
  if (is.null(y.ID) || !(y.ID %in% names(y))) {
    stop("y.ID must be specified and must match a column name in `y`.")
  }
}

if (anyNA(x[[x.ID]])) stop("x.ID column contains NA values.")
if (anyNA(y[[y.ID]])) stop("y.ID column contains NA values.")
if (anyDuplicated(x[[x.ID]])) stop("x.ID column contains duplicate values.")
if (anyDuplicated(y[[y.ID]])) stop("y.ID column contains duplicate values.")
  
  # name the rows
  rownames(x) <- x.rownames <- as.character(as.data.frame(st_drop_geometry(x))[,x.ID])
  rownames(y) <- y.rownames <- as.character(as.data.frame(st_drop_geometry(y))[,y.ID])
  
  # Split the data into chunks for parallel processing
  y.n <- nrow(y)
  indices <- split(1:y.n, cut(1:y.n, y.chunks, labels = FALSE))
  names(indices) <- paste0("c", seq_len(length(indices)))
  
  
  # split y, and store as elements of a list
  y_chunks.list <- lapply(indices, function(chunk_i) {
    y_chunk <- y[chunk_i,]
    return(y_chunk)
  })
  
  
  dtThreads <- getDTthreads()
  setDTthreads(1)
  
  if (x.ID == y.ID) {
    y.ID <- paste0(y.ID, "_y")
  }
  
  tryCatch({
    ## Step 1 ####
    importAnalysisObjects <- c(
      "x",
      "y_chunks.list",
      "y.ID",
      "x.ID",
      "tmpDir",
      "maxDist",
      "squareMatrix",
      "geodesic"
    )
    
    
    
    
    cl <- makeCluster(n_cores)
    ## Step 2: Load the necessary R package(s) into the workers ####
    ## N.B. length(cl) is the number of child processes in the cluster
    par.setup <- parLapply( cl, 1:length(cl),
                            function(xx) {
                              require(sf)
                              require(data.table)
                              # require(dplyr)
                            })
    
    cat("\nLoading objects into workers\n")
    ## Step 3: Distribute the necessary R objects. ####
    clusterExport( cl, importAnalysisObjects, envir = environment())
    
    if (ramSave & outStyle == "long") {
      loops <- round(y.chunks / n_cores)
      
      # start_chunk <- seq(1, length(y_chunks.list), n_cores)
      # end_chunk <- c(start_chunk[2:length(start_chunk)] - 1, length(y_chunks.list))
      
      # if (start_chunk[length(start_chunk)] >= end_chunk[length(end_chunk)] & sum(start_chunk == end_chunk) != length(start_chunk)) {
      #   start_chunk <- start_chunk[1:length(start_chunk) - 1]
      #   end_chunk <- c(end_chunk[1:length(end_chunk - 2)], length(y_chunks.list))
      # }

      # Robust start/end windows that cover all chunk indices exactly once
      K <- length(y_chunks.list)
      start_chunk <- seq(1L, K, by = n_cores)
      end_chunk   <- pmin(start_chunk + n_cores - 1L, K)

      # Optional sanity check (keep during testing)
      covered <- unlist(Map(`:`, start_chunk, end_chunk))
      stopifnot(identical(covered, seq_len(K)))




      cat("\nStarting distance calculations.\n")
      
      time1 <- Sys.time()
      
      matrixFilePaths.list <- list()
      
      
      for (i in 1:length(start_chunk)) {
        # Testing
        # i <- 1
        
        ## Step 4: Do the calculation ####
        cat(paste0("\nStarting chunks ", start_chunk[i], " to ", end_chunk[i], " of ", end_chunk[length(end_chunk)], ".\n"))
        matrix_chunks.list <- parLapplyLB(cl, start_chunk[i]:end_chunk[i], function(y_chunk_i) {
          
          # y_chunk_i <- 1
          
          # switched to make a longer format
          y_chunk <- y_chunks.list[[y_chunk_i]]
          
          if (geodesic) {
            require(lwgeom)
            dist_matrix_chunk <- lwgeom::st_geod_distance(x, y_chunk)
          } else {
            dist_matrix_chunk <- st_distance(x, y_chunk)
          }
          
          colnames(dist_matrix_chunk) <- rownames(y_chunk) |> as.character()
          rownames(dist_matrix_chunk) <- rownames(x) |> as.character()
          
          # convert to data.table
          dist_matrix_chunk.dt <- setDT(as.data.table(dist_matrix_chunk, keep.rownames = x.ID))
          rm(dist_matrix_chunk)

          dist_matrix_long.dt <- data.table::melt(dist_matrix_chunk.dt, id.vars = x.ID, variable.name = y.ID, value.name = "dist_units")
          rm(dist_matrix_chunk.dt)
          
          # filter to only those less than or equal to the max distance
          if (!is.null(maxDist)) {
            dist_matrix_long.dt <- dist_matrix_long.dt[as.numeric(dist_units) <= maxDist]
          }
          
          if (squareMatrix == T) {
            
            # Convert factor columns to character
            dist_matrix_long.dt[, (x.ID) := as.character(get(x.ID))]
            dist_matrix_long.dt[, (y.ID) := as.character(get(y.ID))]
            
            # remove diagonals
            dist_matrix_long.dt <- dist_matrix_long.dt[get(x.ID) != get(y.ID)]
            
            if (uniquePairs) {
              # Create a new key that sorts pharLocID_1 and pharLocID_2
              dist_matrix_long.dt[, pair := pmin(get(x.ID), get(y.ID))]
              dist_matrix_long.dt[, pair2 := pmax(get(x.ID), get(y.ID))]
              
              # Remove duplicates based on the new key
              dist_matrix_long.dt <- dist_matrix_long.dt[!duplicated(dist_matrix_long.dt[, .(pair, pair2)])]
              
              # Remove the temporary keys
              dist_matrix_long.dt[, `:=`(pair = NULL, pair2 = NULL)]
            }
            
          }
          
          
          # save everything
          savePath <- file.path(tmpDir, paste0("distanceMatrixChunk_", y_chunk_i, ".rds"))
          saveRDS(dist_matrix_long.dt, file = savePath)
          
          # remove unused matrix
          rm(dist_matrix_long.dt)
          
          return(savePath)
          
        })
        
        matrixFilePaths.list <- append(matrixFilePaths.list, matrix_chunks.list)
        
        cat(paste0("\nCalculated and saved chunks ", start_chunk[i], " to ", end_chunk[i], " of ", end_chunk[length(end_chunk)], ".\n",
                   "Now Saving the chunk to RDS."))
        
        # # data.table test
        # dist_matrix_chunk.dt <- rbindlist(matrix_chunks.list)
        # rm(matrix_chunks.list)
        # fwrite(dist_matrix_chunk.dt, file = file.path(tmpDir, paste0("distanceMatrixChunk_", i, ".rds")))
        # rm(dist_matrix_chunk.dt)
        
        rm(matrix_chunks.list)
        gc()
        
        # cat(paste0("\nSaved data chunk to ", file.path(tmpDir, paste0("distanceMatrixChunk_", i, ".rds")), ".\n"))
        tdif <- Sys.time() - time1
        cat(paste0("\nElapsed so far: ", round(tdif, 2), " ", attr(tdif, "units"),".\n"))
        
      }
      
      
      # # data.table test
      # matrix_chunks.list <- vector(mode = "list", length = length(start_chunk))
      # matrix_chunks.list[[1]] <-  fread(file = file.path(tmpDir, paste0("distanceMatrixChunk_", 1, ".rds")))
      # 
      # for (i in 2:length(start_chunk)) {
      #   
      #   matrix_chunks.list[[i]] <- fread(file = file.path(tmpDir, paste0("distanceMatrixChunk_", 1, ".rds")))
      #   
      # }
      
      
    } else {
      stop("Not yet set up to run without ramsave")
      
      gc()
      
    }
    
    
    
    
  }, 
  finally = {
    stopCluster(cl)
  }
  )
  
  cat("\nFinished calculation. Now retrieving saved chunks\n")
  
  totalLength <- 0
  
  setDTthreads(n_cores)
  
  time2 <- Sys.time()
  for (i in 1:length(start_chunk)) {
    
    # make filepaths
    filePaths <- c()
    fp_index <- 0
    for (j in start_chunk[i]:end_chunk[i]) {
      fp_index <- fp_index + 1
      filePaths[fp_index] <- paste0(tmpDir, "/distanceMatrixChunk_", j,".rds")
    }
    rm(fp_index)
    
    # send message
    cat(paste0("\nReading chunks ", start_chunk[i], " through ", end_chunk[i], "."))
    
    # read in chunks to data_tables object
    data_tables <- lapply(filePaths, readRDS)
    tdif <- Sys.time() - time2
    cat(paste0("\nRead in RDS\nElapsed so far: ", round(tdif, 2), " ", attr(tdif, "units"),".\n"))
    
    # bind into a single data table
    dist_matrix_chunk.dt <- data.table::rbindlist(data_tables)
    
    tdif <- Sys.time() - time2
    cat(paste0("\nDid the Rbind\nElapsed so far: ", round(tdif, 2), " ", attr(tdif, "units"),".\n"))
    
    totalLength <- totalLength + nrow(dist_matrix_chunk.dt)
    
    data.table::fwrite(dist_matrix_chunk.dt, file.path(tmpDir, paste0("dm_", start_chunk[i],"to", end_chunk[i],".csv")))
    
    rm(data_tables)
    gc()
    
    cat(paste0("\nDone with chunks ", start_chunk[i], " through ", end_chunk[i], ".\n"))
    tdif <- Sys.time() - time2
    cat(paste0("\nRetrieving data has taken so far: ", round(tdif, 2), " ", attr(tdif, "units"),".\n"))
    
  }
  
  tdif <- Sys.time() - time1
  cat(paste0("\nElapsed so far: ", round(tdif, 2), " ", attr(tdif, "units"),".\n"))
  
  cat(paste0("\n\nFinal dataset will be of length: ", totalLength, "\n."))
  
  # Read .rds files in R
  
  cat("\nStarting final merge by loading data.\n")
  
  file_paths <- paste0(tmpDir, paste0("/dm_", start_chunk,"to", end_chunk,".csv"))
  
  colClass <- c("character", "character", "numeric")
  
  data_tables <- lapply(file_paths, function(fp) {
    data.table::fread(fp, colClasses = colClass)
  })  
  
  cat("\nFinished reading data. Now performing rowbind\n")
  
  time_bind1 <- Sys.time()
  return.matrix <- data.table::rbindlist(data_tables)
  time_bindTotal <- Sys.time() - time_bind1
  cat(paste0("\nRbind time: ", round(time_bindTotal, 2), " ", attr(time_bindTotal, "units"),".\n"))

  
  # Bind data togethes
  rm(data_tables)
  
  # save if requested
  if (!is.null(outDir)) {
    
  }
  
  
  time_bindTotal <- Sys.time() - time0
  cat(paste0("\nTotal processing time time: ", round(time_bindTotal, 2), " ", attr(time_bindTotal, "units"),".\n"))
  
  if (deleteTemp) {
    unlink(tmpDir, recursive = T)
  }
  
  
  return(return.matrix)
}




