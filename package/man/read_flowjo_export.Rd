\name{read_flowjo_export}
\alias{read_flowjo_export}
\title{read flowjo export}
\description{Reads a FlowJo channel or scale-value export folder into one tidy table with one row per cell and one column per marker.}
\details{The detector part of the exported column names is removed ("CD11c : AF647 - Area" becomes "CD11c"), columns matching \code{drop} (scatter, live/dead, time) are left out, and the values are logicle-transformed with \code{flowCore::logicleTransform} using the parameters w, t, m and a. The returned table also carries the file name, the name of the containing folder, the plate well taken from the file name, and the full path. Donors, conditions and replicates are not assigned: that mapping belongs to the experiment project. flowCore is a suggested package and is needed only when logicle = TRUE.}
\seealso{\code{\link[flowCore]{logicleTransform}}}
