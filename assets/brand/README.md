# CoSCAD brand assets

Intent: Keep the approved Toolpath artwork and the editor glyphs together without changing how CoSCAD opens, compiles, or exports files.

**Toolpath (C3)** is a plan view of a mounting plate. The two bores and nested outlines are the main motif. The grid, centre marks, and dimension lines give the full art its blueprint look.

- [Blueprint lockup](coscad-toolpath-lockup.svg) for documentation and larger surfaces. Its lettering is outlined; it does not require a font.
- [Square blueprint mark](coscad-toolpath.svg) without the wordmark. It is also the source for the [128 px VS Code listing icon](../../vscode/icon.png).
- [Light-background glyph](../../vscode/icons/coscad-light.svg) and [dark-background glyph](../../vscode/icons/coscad-dark.svg) for small surfaces. They preserve the same nested outline and drop details that do not read at 16 px.

The two editor glyphs cover both `.coscad` and `.assemble` through the existing language contribution. An active file icon theme can supply its own icons instead. No file icon theme or association is changed.
