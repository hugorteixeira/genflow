\name{gen_subtitle_track}
\alias{gen_subtitle_track}
\title{Resolve timed subtitle cues to a portable track}
\usage{gen_subtitle_track(cues, style = list(), inputs = list())}
\arguments{
\item{cues}{A list of timed entries from the subtitles block contract.}
\item{style}{Optional typography and background settings.}
\item{inputs}{Named plain text values for cues that reference input ports.}}
\value{A genflow-subtitles version 1 document with resolved text and styling.}
\description{Use milliseconds from the scene start or a named plan. An optional voice binding follows the source audio through trims, splits and speed changes.}
