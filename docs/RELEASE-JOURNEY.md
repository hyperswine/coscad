# Installed editor-to-slicer release test

Run this on a desktop with VS Code and a slicer. Use the CLI archive and VSIX from the same candidate run. Verify the archive using its supplied SHA-256 file, extract it and run its `coscad doctor`. Record the commit, operating system, editor and slicer versions with the result.

1. Create a temporary workspace and separate VS Code user-data and extension directories. Install the candidate VSIX with `code --user-data-dir PROFILE --extensions-dir EXTENSIONS --install-extension CANDIDATE.vsix`. In that profile’s user settings, set `coscad.executableCommand` to the absolute path to the extracted executable.
2. Copy `examples/assemble/plan/corner_pair.assemble`, `corner_inside.coscad`, `rail2020.coscad` and `rail2020_300.coscad` from the archive into one fresh workspace directory. For a second, physically tested assembly, copy only the original `models/orbit-tower/*.coscad` sources and `orbit-tower.assemble` from the matching commit into a separate directory. Starting with sources alone makes stale plans and meshes detectable.
3. Open each assembly in the editor. Change a part filename to a nonexistent file. Verify that an error naming that file appears, correct the filename and verify that the error clears. Run **COSCAD: Build Plan with step images** and **COSCAD: Manufacture**. Expect a PNG for every step in the plan JSON, plus a bed STL and manufacturing manifest.
4. Import the newly generated Tower bed STL in the slicer. Verify the imported geometry and record the slicer’s dimensions and object or shell count. Saving a project and reopening it provides an additional import check.

The editor actions in step 3 can also run inside a real VS Code extension host using [the test driver](../vscode/test-release-journey.js). Set `COSCAD_JOURNEY_ASSEMBLIES` to a JSON array of absolute paths to the fresh assemblies. Create an empty driver extension directory with a package.json containing a name, version and compatible VS Code engine. Launch VS Code with the workspace, the same isolated profile and extensions directory, `--extensionDevelopmentPath` pointing to the empty driver, and `--extensionTestsPath` pointing to the test file. The CoScad extension under test must come from the installed VSIX. Check the test-host result and generated artifacts before recording a pass.

## M1 Mac mini result, 2026-12-01

Candidate `ea45d8c` from [release run 46451078146](https://github.com/hyperswine/coscad/actions/runs/46451078146) passed the STL handoff on arm64 macOS 27.0.1. The checks used the checksum-verified CLI 1.6.0.0, packaged VSIX 0.7.2, VS Code 1.142.0 and official Bambu Studio 02.08.02.61. Both editor journeys reproduced on fresh source copies. The editor identified the missing file, cleared its diagnostic after correction, and generated the illustrated plan and bed through the extension commands. Neither plan reported design errors.

| Assembly | Assembly parts | Illustrated steps | Beds | Slicer-reported parts on bed | STL bounds (mm) | Manifold |
| --- | ---: | ---: | ---: | ---: | --- | --- |
| Bundled corner pair | 3 | 3 | 1 | 1 | 20 × 20 × 20 | Yes |
| Original Orbit Tower | 20 | 19 | 1 | 20 | 241 × 111.923 × 20 | Yes |

Bambu Studio imported both STLs and exported both to 3MF. Both archives passed the ZIP integrity check. An additional CLI readback of the corner 3MF with `--info` exited on SIGSEGV in `Slic3r::CLI::run`. The saved-project round trip remains unverified. The Tower STL was also handed to the GUI. The dimensions and part counts above came from the slicer’s STL importer. This release test stops before slicing or sending a print.
