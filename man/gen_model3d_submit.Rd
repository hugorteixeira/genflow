\name{gen_model3d_submit}
\alias{gen_model3d_submit}
\alias{gen_model3d_preflight}
\alias{gen_model3d_poll}
\alias{gen_model3d_collect}
\title{Generate a GLB from a reference image with ComfyUI}
\usage{
gen_model3d_preflight(timeout = 8)
gen_model3d_submit(image, key, timeout = 60)
gen_model3d_poll(receipt, timeout = 30)
gen_model3d_collect(receipt, directory, timeout = 60)
}
\arguments{\item{image}{Local reference image.}\item{key}{Unique submission key.}\item{timeout}{HTTP timeout in seconds.}\item{receipt}{Returned submission or poll receipt.}\item{directory}{Local output directory.}}
\description{Submit once, poll the saved receipt, and collect the model. Configure the server with GENFLOW_COMFYUI_URL. The default Hunyuan3D 2.1 graph can be replaced with an API-format graph specified by GENFLOW_COMFYUI_WORKFLOW containing a single LoadImage and SaveGLB.}
\value{A submission receipt, poll status with receipt, or downloaded GLB path.}
