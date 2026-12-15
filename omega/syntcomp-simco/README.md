# SYNTCOMP TGBAs (SimCo benchmark)

**[original source](https://github.com/DavidDokoupil/SimCo/tree/main/experiments/benchmarks/syntcomp)**
(commit [`fa98c5b`](https://github.com/DavidDokoupil/SimCo/tree/fa98c5b9c0634e9a865fb3373daf20f5f9ce7ad2/experiments/benchmarks/syntcomp))

This directory holds the **SYNTCOMP** benchmark that was used to evaluate the SimCo
complementation of transition-based generalized Büchi automata (TGBAs) in [1]. It
contains 209 TGBAs in the [HOA format](https://adl.github.io/hoaf/).

## How the automata were obtained

According to the SimCo authors, the automata were obtained like this:

1. The TLSF specifications of the
   [SYNTCOMP benchmarks](https://github.com/SYNTCOMP/benchmarks/tree/master/tlsf) [2, 3]
   were converted to LTL with `syfco`, using the default instances of the parametric
   specifications. This gives 959 formulae, listed in
   [`tlsf.csv`](https://github.com/DavidDokoupil/SimCo/blob/main/experiments/benchmarks/syntcomp/tlsf.csv).
2. Each formula was translated with Spot's [4] `ltl2tgba` (Spot 2.14.5), with a 60 s timeout.
3. Automata with an empty language and automata with a single acceptance set were removed.

The translation timeout means that the result depends on the machine. Use the automata
here, not a rebuilt set, to compare with the results in [1].

## Files

`hoa/NNN_<source>.hoa`: one automaton per file.

* `NNN` is the 1-based position of the automaton in the original
  `SYNTCOMPAutomata.hoa.gz`, so it matches the `autfilt -N` index and the result files
  `results/paper/syntcomp/<idx>.csv` in the SimCo repository.
* `<source>` is the TLSF specification the automaton was made from. It is taken from the
  automaton's `name:` header, with `/` replaced by `__` and the `.tlsf` suffix removed.

The files are the original `SYNTCOMPAutomata.hoa.gz`, split at `--END--` with no other
change. Concatenating `hoa/*.hoa` in name order gives the original file byte for byte.

## License

The automata come from the SimCo repository, which is distributed under the GNU General
Public License v3.0; a copy is in [`LICENSE`](LICENSE). The SYNTCOMP benchmarks they are
derived from are distributed under the
[Creative Commons Attribution 4.0 International License](https://github.com/SYNTCOMP/benchmarks/blob/master/LICENSE-CC-BY).
If you use these automata, please cite [1] and SYNTCOMP [2].

## References

[1] David Dokoupil, Jan Strejček: *Simple Complementation of Generalized Büchi Automata*.
LPAR 2026. Tool and experiments: <https://github.com/DavidDokoupil/SimCo>.

[2] Swen Jacobs, Guillermo A. Pérez, Remco Abraham, Véronique Bruyère, Michaël Cadilhac,
Maximilien Colange, Charly Delfosse, Tom van Dijk, Alexandre Duret-Lutz, Peter Faymonville,
Bernd Finkbeiner, Ayrat Khalimov, Felix Klein, Michael Luttenberger, Klara Meyer,
Thibaud Michaud, Adrien Pommellet, Florian Renkin, Philipp Schlehuber-Caissier,
Mouhammad Sakr, Salomon Sickert, Gaëtan Staquet, Clément Tamines, Leander Tentrup,
Adam Walker: *The Reactive Synthesis Competition (SYNTCOMP): 2018–2021*.
International Journal on Software Tools for Technology Transfer 26(5), 551–567, 2024.
<https://doi.org/10.1007/s10009-024-00754-1>. Benchmarks:
<https://github.com/SYNTCOMP/benchmarks>.

[3] Swen Jacobs, Felix Klein, Sebastian Schirmer: *A High-Level LTL Synthesis Format:
TLSF v1.1*. SYNT 2016, EPTCS 229, 112–132, 2016. <https://doi.org/10.4204/EPTCS.229.10>.

[4] Alexandre Duret-Lutz, Etienne Renault, Maximilien Colange, Florian Renkin,
Alexandre Gbaguidi Aisse, Philipp Schlehuber-Caissier, Thomas Medioni, Antoine Martin,
Jérôme Dubois, Clément Gillard, Henrich Lauko: *From Spot 2.0 to Spot 2.10: What's New?*
CAV 2022, LNCS 13372, 174–187. Springer, 2022. <https://doi.org/10.1007/978-3-031-13188-2_9>.
