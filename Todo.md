# Todos:
# Todos

- ✅ Add more tests
    - Current status: more tests have been added (coverage expanded).
    - Remaining actions:
        - Add pixel-precision rendering tests
        - Add text rendering tests
        - Expand shape/edge-case coverage

- ⬜ Add game functionality
    - Current status: nothing implemented
    - Actions:
        - Design simple game-loop API (state update + render callbacks)
        - Expose input handling hooks
        - Add example game demonstrating state updates

- ✅ Refactor and document public interface
    - Current status: public API is split across `Graphics.Compose`, `Graphics.Compose.Translate`, and `Graphics.Compose.Color`.
        - Predefined colors and color constructors are exported from `Graphics.Compose.Color`.
        - There is a fair amount of Haddock documentation, but examples are still missing.
    - Actions:
        - Ensure stable, minimal exports from each module
        - Add usage examples demonstrating the public API

- ⬜ Improve polygon & curve support
    - Current status: `CurveSegment` and `PulledPoint` are fully defined in `Data.hs` and have bounding-box support in `Section.hs`. However, the renderer (`OpenGL/Picture.hs`) ignores control points: `Curve` draws a straight line between endpoints only, and `Polygon` ignores `lpull`/`rpull`/`langle`/`rangle` on `PulledPoint`.
    - Actions:
        - Implement real cubic Bézier rendering in `drawAtomicShape` for `Curve`
        - Implement Bézier edge rendering for `Polygon` when pull magnitudes are non-zero

- ⬜ Better documentation
    - Current status: Haddock docs present for many symbols; examples lacking
    - Actions:
        - Create a README with basic usage examples
        - Add module-level Haddock examples for `Graphics.Compose*`
        - Add small example programs in `test/` or `examples/`

- ✅ More modularity (implementation)
    - Current status: implementation is more modular and organized under `lib/Graphics/Compose/`

- ⬜ (low priority) SDF / vector text rendering
    - Current status: text is rasterized to a bitmap at render time; pixelates when scaled up
    - Actions:
        - Investigate signed distance field (SDF) texture approach for resolution-independent text
        - Or tesselate glyph outlines directly into GL geometry for true vector rendering

- ⬜ (future) Split into multiple cabal packages (mono-repo)
    - Planned packages and deps:
        - `gcompose-geometry`  — `Picture.Geometry`; no internal deps
        - `gcompose-core`      — `Picture.{Data,Section,Transform,Color,Bitmap}`; deps: gcompose-geometry, FontyFruity
        - `gcompose-create`    — image/layout creation functions (`circle`, `rectangle`, `above`, etc.); deps: gcompose-core
        - `gcompose-text`      — default font via `unsafePerformIO`, so `text :: Color -> Int -> Text -> Image` works without users managing fonts; deps: gcompose-core
        - `gcompose-render`    — OpenGL rendering (includes text-to-texture via Rasterific); deps: gcompose-core, openGl
        - `gcompose-game`      — GLFW window, event loop, input handling (like gloss); deps: gcompose-render; absorbs `displayGL`/`displayGLFull` from `Internal.Image`, deps:gcompose-render, OpenGL, GLFW
        - `gcompose-export`    — thin wrapper: saves rendered output to file; deps: gcompose-render + external standalone GLFW→file package (see below)
        - `gcompose-all`       — re-exports main API of all the above
        - `gcompose-gloss`     — conversion to/from Gloss `Picture`; deps: gcompose-core, gloss. This is lower priority than the others.
    - API thoughts:
        - `gcompose-geometry` should have `Vector`, `Translation`, `Scale`, and `Angle` functions. ✅ `Num Angle` and `Floating Angle` instances removed; `fromDeg`/`fromRad` constructors in place. ✅ `Transform` accumulator type exists.
        - `gcompose-core` shouldn't allow access to `Image` constructor, as that is prone to bugs (currently it is still accessible). It may export a polygon function, which optimizes creating a polygon with only normal points. The `useTransformation` function would probably become the main function for manipulating `Image`s. Also, smart constructors should be added to avoid redundant `Transform`s or `Scale`s. Note: `Picture.Data` currently imports `Graphics.Gloss (BitmapData)` directly into the core data type via `NPAtomicShape`; to make `gcompose-core` render-agnostic this would need to be abstracted (e.g. a type parameter or a custom bitmap wrapper).
        - `gcompose-create` will have 3 image kinds: dynamically created images (take render size as an argument — not yet implemented), translated images (`Graphics.Compose.Translate` exists), and standard images (`Internal.Image` exists with `above`, `beside`, `overlay`, `grid`, etc.).
        - `gcompose-text` will simply use `unsafePerformIO` to obtain a font, and then defines `defaultFont`, `defaultTextInfo`, and `text :: Color -> Float -> Text -> Image`
        - `gcompose-render` contains a function `drawImage :: Settings -> State -> Image -> IO State` (not yet implemented; currently `renderImage :: State -> Float -> Image -> IO ()` with no `Settings` type and no state threading)
        - `gcompose-game` contains the window making functions and manages events. Currently `displayGL`/`displayGLFull` are in `Graphics.Compose.Window`, but the GLFW window creation and event loop are still in `Internal.OpenGL.Render` mixed with the render pipeline.
        - `gcompose-export` contains exporting to JuicyPixels Image, PNG, JPG, etc. Implements the instantiate function using conversion to bitmap then converting back.
        - `gcompose` contains one module that exports the useful bits of the public interfaces of the above.
        - `gcompose-gloss` or `gcompose-brillo` feature conversions to and from their respective `Picture` types. Low priority.

    - External standalone package (separate repo, backend-agnostic):
        - Creates a GLFW window, executes an IO action, and saves it to a file or JuicyPixels image
        - Should theoretically work with brillo, gloss, or gcompose (assuming appropriatly exported internals)
        - `gcompose-export` wraps this
    - Prerequisites before splitting:
        - ✅ `Numeric.Geometry.Angle` module exists with `fromDeg`/`fromRad` constructors; `Num`/`Floating` instances removed
        - ✅ `Translation` and `ScaleFactor` newtypes exist in `Picture.Geometry`
        - ✅ `Transform rotate scale translate` accumulator type exists in `Picture.Geometry` (covers `RotateTranslate`, `RotateScaleTranslate`, etc.)
        - ✅ Define a custom `data Color` with conversions at renderer boundaries (`data Color = Color !Float !Float !Float !Float` in `Picture.Data`; OpenGL conversion isolated to `Internal.OpenGL.Color.toGLColor`)
        - ⬜ Add the top-level modules for each package (no internal modules)
        - ✅ Extract `displayGL`/`displayGLFull` out of `Internal.Image` into `Graphics.Compose.Window`

- ⬜ Proper escape / game final-state handling
    - Current status: display works; game state return/escape not implemented
    - Actions:
        - Define API for returning final game state when a game finishes
        - Add tests or example demonstrating escape behavior
