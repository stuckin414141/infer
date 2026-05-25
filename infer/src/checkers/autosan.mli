type domain

val pp_domain : Format.formatter -> domain -> unit

val checker : domain InterproceduralAnalysis.t -> domain option