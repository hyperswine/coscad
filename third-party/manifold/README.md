# Manifold kernel (vendored)

CoScad links Manifold, licensed under Apache-2.0. Source:
<https://github.com/elalish/manifold>. Exact revision and the configuration the
`-D` flags mirror: [`native-kernel.lock.json`](../../native-kernel.lock.json).

`include/manifold` and `src/` are the upstream trees at that revision, compiled
into the `coscad` library by `cxx-sources` in `coscad.cabal`, so `cabal build`
downloads nothing and needs no CMake. Only what a static, sequential,
CrossSection-enabled build uses is kept: `src/cross_section/cross_section_boolean2.cpp`
(the experimental backend) is omitted. `include/manifold/version.h` is generated
upstream by `cmake/version.h.in` and is checked in here instead, because CMake no
longer runs; `cbits/coscad_manifold.cpp` asserts it against the lock.

To move the pin: copy `include/manifold/` and `src/` from the new revision,
regenerate `version.h` from its `cmake/version.h.in`, update
`native-kernel.lock.json` and the `-D` flags in `coscad.cabal`, then run
`coscad doctor`. Include the accompanying license with distributions that link
the kernel; release archives ship the Manifold, Clipper2 and BOSL2 notices under
`third-party/` together with the native-kernel lock.

## Local patch (2026-12-02)

`src/impl.cpp` differs from the pinned revision in one place:
`SetNormalsAndCoplanar` reads a `thread_local bool coscad_keep_folded_faces`
(defined just above it, false by default). When it is set, a triangle folded
back onto a face's plane, facing the other way, is not joined to that face.

Why: joined, such a triangle takes the face's normal, reads as clockwise in
`RecursiveEdgeSwap` and is removed by edge swaps. That is how thin folded
slivers are cleaned up (the printed threads rely on it), but for a folded
sheet with real area the swaps change the solid: the bin grabber's claw came
back 136.7 mm^3 larger. `cbits/coscad_manifold.cpp` sets the flag only to
re-import an operand whose ordinary import changed its volume, and accepts
that second result only if it is valid and keeps the volume. With the flag
off the file behaves as upstream. Upstream's current `impl.cpp` no longer
reassigns normals in this way. Carry the patch across when moving the pin,
or drop it if the regression test in `test/Tier/Geometry.hs`
(`foldedSheet`) passes without it.
