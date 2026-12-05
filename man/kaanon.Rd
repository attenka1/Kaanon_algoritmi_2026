\name{kaanon}
\alias{kaanon}
\alias{kaanon-package}
\alias{kaanon_notes}
\alias{kaanon_input}
\alias{kaanon_read}
\alias{kaanon_themes}
\alias{kaanon_options}
\alias{kaanon_pc_key}
\alias{kaanon_evaluate}
\alias{kaanon_rank}
\alias{kaanon_generate}
\alias{kaanon_counterpoint_chain}
\alias{kaanon_search_counterpoint_chain}
\alias{kaanon_phrase_chain}
\alias{kaanon_rejection_summary}
\alias{kaanon_debug}
\alias{kaanon_export_voices}
\alias{kaanon_prepare_export}
\alias{kaanon_write}
\title{Canon and counterpoint search engine}
\description{
Create musical notes with \code{kaanon_notes} or read MIDI and MusicXML
with \code{kaanon_read}. Split the input into themes with
\code{kaanon_themes}, set search rules with \code{kaanon_options}, and
generate solutions with \code{kaanon_generate}.
}
\details{
The search reports its termination reason and rejection counts.
Use \code{kaanon_debug} for a printable diagnostic report and
\code{kaanon_write} to export a result. Counterpoint chains can be built
from a bank of solutions with \code{kaanon_counterpoint_chain}, or searched
directly with \code{kaanon_search_counterpoint_chain}.
}
\examples{
notes <- kaanon_notes(0:3, rep(1, 4), c(60, 62, 64, 65))
themes <- kaanon_themes(kaanon_input(notes))
options <- kaanon_options(delays = 1:2, transpositions = c(0, 7))
result <- kaanon_generate(themes, options)
}
