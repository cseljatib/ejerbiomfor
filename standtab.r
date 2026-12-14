#' Creates a stand table, i.e. a table that describes the tree density
#' of a forest segregated by a tree-size variable `y`. The most common
#' example is to use diameter at breast-heigth (i.e., \eqn{d}) as the
#' variable, thus the resulting table is a way to describe the
#' diameter distribution.
#'
#'
#' @details For a given imputed tree list of a sample plot, tree
#' density is computed by classes of the tree-size variable. Note that
#' the imputed-tree list must have all the tree-level variables
#' needed to compute stand-level variables, such as, diameter and plot
#' size.
#'
#' @title Function to creates a stand for a given imputed-tree-list of
#' a sample plot.
#' @param data data frame having the tree list of a sample plot.
#' @param plot.area column name having the plot area in m\eqn{^{2}}{^2}.
#' @param y.for.class a text of the column-name having the tree-size variable to
#' be used to segregated the tree density. By default is `dbh`.
#' @param yclass.amp a numeric value establishing the width of each
#' class of the variable `y.for.class`. The measurement unit must be
#' the same as the one of the variable `y.for.class`. 
#' @param metric is a logic value, the default is to `TRUE`, thus
#' the diameter `d` has to be in cm, and the resulting tree-level
#' basal area will be in m\eqn{^{2}}{^2}. If `metric` is `FALSE`,
#' the diameter `d` has to be in inches, and the computed tree
#' basal area will be in ft\eqn{^{2}}{^2}.
#' @param want.basal.area is a logic value, if set to `TRUE`,
#' the stand basal area, segregated by the classes of the `y.for.class`
#' is added as a column, next to the tree density one. The basal area
#' column by class is expressed in m\eqn{^{2}}{^2}/ha. The default
#' for this option is `FALSE`.
#' @param y a string-vector with the name(s) of the random
#' variable(s) to which the descriptive statistics will be
#' computed.
#' @param factvar (optional) a string having de name of the variable
#' used as factor. Each level of the 'factvar` is a category.
#' @param plot.id (optional) a string having the name of the column
#' with the plot code-number or unique identificator. By default is
#' `NA`, i.e. no plot identifier is used and the stand table is
#' computed for the whole tree list as a single sample unit. When it is
#' provided, the classes of `y.for.class` are assigned on the complete
#' tree list, so all the sample plots share exactly the same class
#' bounds, and the option `out.byplotid` controls how the output is
#' delivered.
#' @param out.byplotid (optional) logical, only used when `plot.id` is
#' provided. If `TRUE`, the stand table is segregated by each
#' `plot.id`. If `FALSE` (by default), the average stand table of the
#' n plot.ids is computed: for each exact size class (and factor
#' level), the mean over the plots of each stand variable is obtained,
#' taking a class not present in a plot as zero density or basal area
#' for that plot; the averaged tree-height variables only use the
#' plots where the class is present.
#' @param add.total.row (optional) logical. If `TRUE`, a final row
#' named "Total" is appended to the stand table of each group (i.e.,
#' to each `plot.id` when `out.byplotid = TRUE`, and to each level of
#' `factvar` if provided). The density, basal area and aggregated
#' variables are summed, while the averaged tree-height variables are
#' weighted by the tree density. By default is `FALSE`.
#' @param end.name.agrevarcd (optional) a string, by default is "ha.cl"   
#' @param name.nstandcd (optional) a string, by default is "nha.cl".
#' @param name.gstandcd  (optional) a string, by default is "gha.cl".
#' @param have.hm (optional) logical, by default equal to TRUE.
#' @param name.hcd (optional) a string, by default is "Hm".
#' @param htree.var (optional) a string with the name of the
#' column(s) in the tree list file having the tree height variable(s), by
#' default is set to NA.
#' @param vtree.var optional) a string with the name of the
#' column in the tree list file having the tree volumen, by default
#' uses "v".
#' @param name.vstandcd  (optional) a string, by default is "vha.cl".
#' @param ... aditional options for basic stats functions.
#'
#' @return Returns a stand table. If `add.total.row = TRUE`, a
#' final "Total" row is appended to the table of each group. The
#' output keeps its call, thus it can be re-evaluated with
#' `update()`; see `update.standtab()`.
#'
#' @author Christian Salas-Eljatib.
#' @references
#' - Salas-Eljatib C. 2025. Biometría y Modelación Forestal.
#'  Borrador de libro, en revisión. 352 p.
#'
#' @examples
#'
#' ## Dataframe to be used
#' df<-biometrics::eucaplot2
#' #see the metadata by typing ?eucaplot2
#' head(df)
#' datana::descstat(df[,c("dap","atot")])
#' ## Preparing the treelist, in the required format
#' df$parce<-1;df$sup.plot<-500;amp.diam=2;
#' out<-standtab(data=df,plot.area="sup.plot",y.for.class = "dap",
#'               yclass.amp = amp.diam)
#' out
#' #the following sum
#' sum(out$nha.class)
#' # must be equal to the stand-level density (in trees/ha)
#' df$expf<-10000/df$sup.plot;sum(df$expf)
#' # Do you want to add the stand basal area segregated by `y.for.class`
#' out2<-standtab(data=df,plot.area="sup.plot",y.for.class = "dap",
#'                yclass.amp = amp.diam, want.basal.area = TRUE)
#' out2
#' #the following sum
#' sum(out2$gha.class)
#' # must be equal to the stand-level basal area (in m2/ha)
#' df$g<-gtree(x=df$dap);df$gtree.ha<-df$g*df$expf;sum(df$gtree.ha)
#' # Stand table using several plots. The size classes are assigned
#' # once on the complete tree list, so all the plots share exactly
#' # the same class bounds. By default, the average stand table of
#' # the n plot.ids is computed
#' df2<-biometrics::radiatapl2
#' df2$sup.plot<-150
#' out3<-standtab(data=df2,plot.area="sup.plot",y.for.class = "dap",
#'                yclass.amp = amp.diam, plot.id = "parce")
#' out3
#' # If 'out.byplotid = TRUE', the stand table is segregated by plot.id
#' out4<-standtab(data=df2,plot.area="sup.plot",y.for.class = "dap",
#'                yclass.amp = amp.diam, plot.id = "parce",
#'                out.byplotid = TRUE)
#' out4
#' # Add a final row with the stand totals
#' standtab(data=df2,plot.area="sup.plot",y.for.class = "dap",
#'          yclass.amp = amp.diam, plot.id = "parce",
#'          out.byplotid = TRUE, add.total.row = TRUE)
#' @rdname standtab
#' @export
#'
##@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
standtab <- function(data, plot.area, y.for.class="dbh", yclass.amp,
                     metric = TRUE, want.basal.area = FALSE,y=NA,htree.var=NA,factvar = NA,
             name.nstandcd="nha.cl",
             name.gstandcd="gha.cl",
             have.hm=TRUE,name.hcd="hm.cl",
             vtree.var=NA,name.vstandcd="vha.cl",
             end.name.agrevarcd="ha.cl",
             plot.id=NA,out.byplotid=FALSE,add.total.row=FALSE,...)
{
    cl <- match.call()
    df <- data
    df$plot.area <- df[, plot.area]    
    df$expf <- 10000/df$plot.area
    ##- the size classes are assigned once, on the complete tree list,
    ##- so all the sample plots share exactly the same class bounds
    df <- datana::assigncl(data = df, variable = y.for.class, wclass = yclass.amp)
    name.yclass <- names(df[ncol(df)])
    col.h <- datana::findColumn.byname(df, name.yclass)
    df$y.class <- df[, col.h]

df$y.class[df$y.class == 0] <- yclass.amp
  df[[name.yclass]][df[[name.yclass]] == 0] <- yclass.amp    

# Check if grouping factors are provided
  has.fact <- !all(is.na(factvar))
  if (has.fact) {
    factvar <- factvar[!is.na(factvar)]
  }

# Check if a plot identifier is provided (optional)
  has.plotid <- !all(is.na(plot.id))
  if (has.plotid) {
    plot.id <- plot.id[!is.na(plot.id)][1]
    df$plot.id <- df[, plot.id]
  }
  if (out.byplotid && !has.plotid) {
    stop("standtab(): 'out.byplotid = TRUE' requires the option 'plot.id' ",
         "(the name of the column with the plot identifier).")
  }
  ##- if the plot identifier is also given in 'factvar', it is removed
  ##- from 'factvar' to avoid duplicated columns in the output
  if (has.plotid && has.fact && plot.id %in% factvar) {
    factvar <- factvar[factvar != plot.id]
    message("standtab(): 'factvar' includes the plot identifier '",
            plot.id, "', thus it is removed from 'factvar'; ",
            "the grouping is already done by 'plot.id'.")
    if (length(factvar) == 0) {
      has.fact <- FALSE
    }
  }
  
# Grouping list: plot.id first, then factvar, then the size class
  group_list <- list()
  if (has.plotid) {
    group_list[[plot.id]] <- df$plot.id
  }
  if (has.fact) {
    group_list <- c(group_list, as.list(df[, factvar, drop = FALSE]))
  }
  group_list$y.class <- df$y.class

    ##? stand table pure
out_array <- tapply(df$expf, group_list, sum)
  out_array[is.na(out_array)] <- 0
  
  if (has.fact || has.plotid) {
    out <- as.data.frame.table(out_array, responseName = name.nstandcd)
    out$y.class <- as.numeric(as.character(out$y.class))
  } else {
    y.class <- sort(as.numeric(names(out_array)))
    #out <- data.frame(y.class = y.class, nha.cl = as.numeric(out_array))
   out <- data.frame(y.class = y.class)
out[[name.nstandcd]] <- as.numeric(out_array) 
  }
  
    names(out)[names(out) == "y.class"] <- name.yclass
    
    ## out <- tapply(df$expf, df$y.class, sum)
    ## nha.class <- out
    ## y.class <- sort(as.numeric(names(nha.class)))
    ## out <- data.frame(y.class, nha.class)
    ## names(out)[1] <- name.yclass

##? Pure stand table and basal area
    if(want.basal.area==TRUE){
    df$y.for.class <- df[, y.for.class]        
    df$g <- gtree(x = df$y.for.class, metric = metric)
    df$gtree.ha <- df$g * df$expf                   
    ## out2 <- tapply(df$gtree.ha, df$y.class, sum)
    ## gha.class <- out2
    ## out <- data.frame(y.class, nha.class,gha.class)
    ## names(out)[1] <- name.yclass

out2_array <- tapply(df$gtree.ha, group_list, sum)
    out2_array[is.na(out2_array)] <- 0
    
    if (has.fact || has.plotid) {
      out2_df <- as.data.frame.table(out2_array, responseName = name.gstandcd)
#      out$gha.cl <- out2_df$gha.cl
out[[name.gstandcd]]<- out2_df[[name.gstandcd]]      
    } else {
                                        #out$gha.cl
out[[name.gstandcd]]<- as.numeric(out2_array)
        
    }

    col.h<-datana::findColumn.byname(out,"gha.cl")
    names(out[col.h])<-name.gstandcd    
    }

## average variables (heights)
  h.class.cols <- character(0)
  if (any(!is.na(htree.var))) {
    for (v in htree.var) {
      hn.aca <- if (is.character(v)) v else names(df)[v]
      
      # Calculate the group mean (excluding NA values if present)
      ## out4 <- tapply(df[[v]], df$y.class, mean, na.rm = TRUE)
      
      ## # Define column name for out (e.g., "h_mean" or "h.class")
      ## hha.class <- paste(hn.aca, "mean", sep = ".")
      ## out[[hha.class]] <- out4
out4_array <- tapply(df[[v]], group_list, mean, na.rm = TRUE)
      hha.class <- paste(hn.aca, ".ave.cl", sep = "")
      
      if (has.fact || has.plotid) {
        out4_df <- as.data.frame.table(out4_array, responseName = hha.class)
        out[[hha.class]] <- out4_df[[hha.class]]
      } else {
        out[[hha.class]] <- as.numeric(out4_array)
      }

 out[[hha.class]][is.nan(out[[hha.class]]) | out[[name.nstandcd]] == 0] <-   NA
      h.class.cols <- c(h.class.cols, hha.class)
      
    }
  }

##? agreggated variables
    if(any(!is.na(y))){
    for (v in y) {
# Get the original column name 
  yn.aca <- if (is.character(v)) v else names(df)[v]
  
  # Create new column name for df and compute values
  y.aca <- paste(yn.aca, "arb.ha", sep = "")
  df[[y.aca]] <- df[[v]] * df$expf
      
      out3_array <- tapply(df[[y.aca]], group_list, sum)
        out3_array[is.na(out3_array)] <- 0

if(!is.na(vtree.var) && yn.aca==vtree.var){yn.aca<-vtree.var}        
      yha.class <- paste(yn.aca, end.name.agrevarcd, sep = "")
      
      if (has.fact || has.plotid) {
        out3_df <- as.data.frame.table(out3_array, responseName = yha.class)
        out[[yha.class]] <- out3_df[[yha.class]]
      } else {
        out[[yha.class]] <- as.numeric(out3_array)
      }        
  ## out3 <- tapply(df[[y.aca]], df$y.class, sum)
  
  ## # Create column name for out
  ## yha.class <- paste(yn.aca, "ha.class", sep = "")
  
  ## # Add out3 directly as a new column to the 'out' data frame
  ## out[[yha.class]] <- out3
     }
    }


##? Average stand table of the n plot.ids
  ##- if 'out.byplotid = FALSE', the mean of each stand variable is
  ##- computed for the exact same combination of factor levels and
  ##- size class; thus a class not present in a plot contributes as
  ##- zero to the mean density and basal area of that plot
  if (has.plotid && !out.byplotid) {
    key.cols <- c(factvar[!is.na(factvar)], name.yclass)
    value.cols <- setdiff(names(out), c(plot.id, key.cols))
    key <- do.call(interaction,
                   c(as.list(out[, key.cols, drop = FALSE]),
                     list(drop = TRUE, lex.order = TRUE)))
    avg.cols <- lapply(out[, value.cols, drop = FALSE], function(z) {
      z.ave <- tapply(z, key, mean, na.rm = TRUE)
      z.ave[is.nan(z.ave)] <- NA
      as.numeric(z.ave)
    })
    key.first <- match(levels(key), as.character(key))
    out <- cbind(out[key.first, key.cols, drop = FALSE],
                 as.data.frame(avg.cols))
    rownames(out) <- NULL
  }

##- if segregated by plot.id, recover the original type of that column
  if (has.plotid && out.byplotid && is.factor(out[[plot.id]])) {
    out[[plot.id]] <-
      if (is.numeric(df[[plot.id]])) as.numeric(as.character(out[[plot.id]]))
      else as.character(out[[plot.id]])
  }

# Sort output rows by plot.id (if kept), factor levels, then size classes
  sort_cols <- c(if (has.plotid && out.byplotid) plot.id,
                 if (has.fact) factvar,
                 name.yclass)
  out <- out[do.call(order, out[, sort_cols, drop = FALSE]), ]
  rownames(out) <- NULL

##? Final row with the stand totals
  if (add.total.row) {
    group.cols <- c(if (has.plotid && out.byplotid) plot.id,
                    if (has.fact) factvar)
    value.cols <- setdiff(names(out), c(group.cols, name.yclass))
    key <- if (length(group.cols)) {
      do.call(interaction,
              c(as.list(out[, group.cols, drop = FALSE]),
                list(drop = TRUE, lex.order = TRUE)))
    } else {
      factor(rep(1, nrow(out)))
    }
    out.list <- lapply(split(out, key), function(tab) {
      tab.total <- tab[1, , drop = FALSE]
      tab.total[[name.yclass]] <- "Total"
      for (cn in value.cols) {
        z <- tab[[cn]]
        if (cn %in% h.class.cols) {
          ##- averaged heights: weighted by the tree density
          w <- tab[[name.nstandcd]]
          ok <- !is.na(z)
          tab.total[[cn]] <- if (!any(ok) || sum(w[ok]) <= 0) NA_real_
                             else sum(w[ok] * z[ok]) / sum(w[ok])
        } else {
          tab.total[[cn]] <- sum(z, na.rm = TRUE)
        }
      }
      rbind(tab, tab.total)
    })
    out <- do.call(rbind, out.list)
    rownames(out) <- NULL
  }

#    col.h<-datana:findColumbyname(out,name.nstandcd)
#    names(out[col.h])<-name.nstandcd
#  out    
  attr(out, "call") <- cl
  class(out) <- c("standtab", class(out))
  return(out)
}

#' Updates a stand table
#'
#' @details The stand table returned by `standtab()` keeps its call,
#' thus it can be re-evaluated with `update()`, either replacing some
#' of its options or adding new ones. The objects referenced in the
#' original call (e.g., the tree list `data`) must still be available
#' in the calling environment.
#'
#' @title Function to update a stand table previously computed.
#' @param object an object of class `standtab`, i.e. the output of
#' `standtab()`.
#' @param ... the options of `standtab()` to be replaced or added.
#' @param evaluate logical. If `TRUE` (by default), the updated stand
#' table is computed. If `FALSE`, the updated call is returned.
#'
#' @return The updated stand table, or the updated call when
#' `evaluate = FALSE`.
#'
#' @author Christian Salas-Eljatib.
#' @references
#' - Salas-Eljatib C. 2025. Biometría y Modelación Forestal.
#'  Borrador de libro, en revisión. 352 p.
#'
#' @examples
#' df<-biometrics::eucaplot2
#' df$sup.plot<-500
#' out<-standtab(data=df,plot.area="sup.plot",y.for.class = "dap",
#'               yclass.amp = 2,want.basal.area = TRUE)
#' # replace an option and add a new one
#' update(out,want.basal.area = FALSE,add.total.row = TRUE)
#' @rdname update.standtab
#' @export
update.standtab <- function(object, ..., evaluate = TRUE) {
  call <- attr(object, "call")
  if (is.null(call)) {
    stop("update.standtab(): 'object' must be an output of standtab() ",
         "(it does not have a 'call' attribute).")
  }
  extras <- match.call(expand.dots = FALSE)$...
  if (length(extras)) {
    existing <- !is.na(match(names(extras), names(call)))
    for (a in names(extras)[existing]) {
      call[[a]] <- extras[[a]]
    }
    if (any(!existing)) {
      call <- as.call(c(as.list(call), extras[!existing]))
    }
  }
  if (evaluate) eval(call, parent.frame()) else call
}
