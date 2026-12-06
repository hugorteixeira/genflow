\name{gen_3d_schema}
\alias{gen_3d_schema}
\alias{gen_validate_3d}
\title{Portable model geometry and stage contracts}
\usage{
gen_3d_schema(kind = c("stage", "geometry"))
gen_validate_3d(document, kind = c("stage", "geometry"))
}
\arguments{\item{kind}{Document type.}\item{document}{A parsed JSON document.}}
\description{Read and validate single-shot staging or reusable hierarchical model geometry. Positions use metres and Y is up. Keyframes use milliseconds and XYZ rotations in degrees.}
\value{A JSON Schema or a validation report with field diagnostics.}
