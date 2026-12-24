# Parametric subassemblies and repeated mates

Intent document for coscad at `d330a04`, 25 December 2026. The changes below are proposed.

## Intent

Describe the frame in terms of rings, uprights and repeated corner joints. In the [cube assembly](../examples/assemble/plan/cube.assemble) a single grounded rail already determines the assembly through named interfaces. The remaining repetition is in the declarations of rails, brackets and the constraints joining them.

## First experiment

Use one corner as a reusable subassembly. Give it named attachment frames, dimensions and hardware choices. Instantiate it at the four corners of a ring, then reuse the ring for the top and bottom. Keep the individual mates at both bracket holes so redundant constraints still detect a twisted or incorrectly sized frame.

Expand a pattern into ordinary assembly instances and constraints before solving. Use stable names derived from semantic positions such as bottom, front and left. Preserve the source location of the definition and the instance path in every diagnostic. Share the expanded data with the existing [assembly resolver](../src/Coscad/Assemble.hs), collision checks, manufacturing manifest and assembly planner.

A rotated joint uses the parent transform. A reflected joint may require a different physical part. Require that choice to be explicit. Retain direct part and mate declarations for unusual joints.

## Evidence to require

Compare the original and expanded cube. Account for twelve rails, sixteen brackets and one panel, including purchased versus printed quantities. Compare solved interface frames within the existing tolerance, loop closure, clearances and fastener access. Change one dimension and check every dependent mate. Deliberately shorten one upright and require a failure naming that corner.

## Open decisions

Can existing recursive assembly declarations express the pattern with a small library? Try that first. Decide how instance overrides and exported frame names survive edits before adding syntax.
