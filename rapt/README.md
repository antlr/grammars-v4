# RAPT Grammar

RAPT (Robot APT) is an object-level robot-assembly description language
created in 1977/1978 at the University of Edinburgh's Department of
Artificial Intelligence (R.J. Popplestone, A.P. Ambler, I.M. Bellos), built
as a deliberate syntactic extension of APT, the numerical-control machining
language. Rather than specifying raw joint motions, a RAPT program states
spatial relationships between named surface features (faces, shafts, holes)
of rigid bodies, and a constraint-solving "network reduction" system derives
the positions and motions needed to actually perform the assembly. RAPT was
used to program the Freddy II robot at Edinburgh, which could assemble toy
wooden models from a heap of parts.

## Source

[School of Informatics, University of Edinburgh](https://www.ed.ac.uk/informatics)
(successor to the Department of Artificial Intelligence where RAPT was
developed)

## Specification

Corner, D.F., Ambler, A.P. and Popplestone, R.J., "Reasoning About the
Spatial Relationships Derived From a RAPT Program for Describing Assembly by
a Robot," *Proceedings of IJCAI 1983*, pp. 842-847:
[landing page](https://ijcai.org/proceedings/1983/203),
[direct PDF](https://ijcai.org/proceedings/1983/0203.pdf).

A local copy is saved at
[`docs/corner-ambler-popplestone-1983.pdf`](docs/corner-ambler-popplestone-1983.pdf).

## Notes

The true complete specification of RAPT's input language is
Popplestone, R.J., Ambler, A.P., and Bellos, I.M., "RAPT: A Language for
describing Assemblies," *Industrial Robot*, Sept. 1978, pp. 131-137 — but
that 1978 paper is not available online anywhere that could be found or
fetched while writing this grammar (not on publisher sites, not via web
search, not via library aggregators). The 1983 IJCAI paper above is the only
primary-source text that could actually be obtained, and it says so itself:
"This section can only give a brief outline of the input language; for a
complete description see (Popplestone, Ambler & Bellos 1978)."

This grammar is therefore a documented-subset grammar, built strictly from
what that "brief outline" actually shows, in the same spirit as this
project's other inherently-partial grammars built from fragmentary sources
(e.g. `opl/`, `clarion/`). It covers:

- Spatial-relationship statements of the form
  `RELATION-NAME / feature OF body, feature OF body[, ...]`, with the
  relation names attested in the source: `AGAINST` (contact between two
  plane faces), `FITS` (a shaft fitting into a hole), `LIN` (one remaining
  degree of spatial freedom, as produced by the paper's standard-solution
  combination of two `AGAINST` relations), and `FIX` (the identity relation
  used for a body that does not move — the source shows this relation as
  effectively a no-variables/no-feature case, so this grammar accepts a bare
  body name after `FIX /` rather than a `feature OF body` pair).
- Action statements of the form
  `MOVE / body[, PARLEL, feature OF body[, distance]]`, in all three forms
  the paper shows: unconstrained (`MOVE / BODY1`), direction-constrained
  (`MOVE / BODY1, PARLEL, SHAFT OF BODY1`), and fully-determined
  (`MOVE / BODY1, PARLEL, SHAFT OF BODY1, 100`). `PARLEL` is the paper's own
  spelling (an abbreviation of "parallel") and is kept verbatim rather than
  "corrected."
- Chaining more than two `feature OF body` operands in a single relation
  statement — the paper's examples only show two, but its discussion of
  multi-body networks and cycles implies relation statements over longer
  chains of bodies, so the grammar treats the operand list as repeatable
  rather than fixed at two.
- One statement per line, a convention that matches every relation/action
  example shown in the source; the source does not show an explicit
  statement terminator character.

Not covered, because the source gives no syntax for it: comments, any
textual program header/title, and the internal, generator-produced feature
names the paper mentions (`FEAT13`, `FEAT23`) — those are accepted anywhere
a plain feature identifier is, since the `ID` lexer rule accepts any such
name, but this grammar makes no attempt to model how a solver would generate
them.

Entry rule: `program`
