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
    - Current status: curve support incomplete; `PulledPoint` currently unused
    - Actions:
        - Implement `CurveSegment` support
        - Support bezier/arc segments in polygons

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
        - `gcompose-core`      — `Picture.{Data,Section,Transform,Color}`; deps: gcompose-geometry, FontyFruity
        - `gcompose-create`    — image/layout creation functions (`circle`, `rectangle`, `above`, etc.); deps: gcompose-core
        - `gcompose-text`      — default font via `unsafePerformIO`, so `text :: Color -> Int -> Text -> Image` works without users managing fonts; deps: gcompose-core
        - `gcompose-render`    — OpenGL rendering (includes text-to-texture via Rasterific); deps: gcompose-core, openGl
        - `gcompose-game`      — GLFW window, event loop, input handling (like gloss); deps: gcompose-render; absorbs `displayGL`/`displayGLFull` from `Internal.Image`, deps:gcompose-render, OpenGL, GLFW
        - `gcompose-export`    — thin wrapper: saves rendered output to file; deps: gcompose-render + external standalone GLFW→file package (see below)
        - `gcompose-all`       — re-exports main API of all the above
        - `gcompose-gloss`     — conversion to/from Gloss `Picture`; deps: gcompose-core, gloss. This is lower priority than the others.
    - API thoughts:
        - `gcompose-geometry` should have `Vector`, `Translation`, `Scale`, and `Angle` functions. The `Num Angle` and `Floating Angle` instances need to be removed in favor of the `degToAngle` and `radToAngle` constructors. If it turns out to be useful in the render pipeline to thread an accumulator, we could have a `Transform`, which represents first `Scale`ing then `Translate`ing.
        - `gcompose-core` shouldn't allow access to `Image` constructor, as that is prone to bugs. The `useTransformation` function would probably become the main function for manipulating `Image`s. Also, smart constructors should be added to avoid redundant `Transform`s or `Scale`s.
        - `gcompose-create` will have 3 images. It will allow for dynamically created images, scilicet, images that take the size to render at as an argument, translated images, which support overlaying, but not above/beside. Finally, standard images, which support above, beside, overlay, and grid.
        - `gcompose-text` will simply use `unsafePerformIO` to obtain a font, and then defines `defaultFont`, `defaultTextInfo`, and `text :: Color -> Int -> Text -> Image`
        - `gcompose-render` contains a function `drawImage :: Settings -> State -> Image -> IO State`
        - `gcompose-game` contains the window making functions and manages events.
        - `gcompose-export` contains exporting to JuicyPixels Image, PNG, JPG, etc. Implements the instantiate function using conversion to bitmap then converting back.
        - `gcompose` contains one module that exports the useful bits of the public interfaces of the above.
        - `gcompose-gloss` or `gcompose-brillo` feature conversions to and from their respective `Picture` types. Low priority.

    - External standalone package (separate repo, backend-agnostic):
        - Creates a GLFW window, executes an IO action, and saves it to a file or JuicyPixels image
        - Should theoretically work with brillo, gloss, or gcompose (assuming appropriatly exported internals)
        - `gcompose-export` wraps this
    - Prerequisites before splitting:
        - Define a custom `data Color` with conversions at renderer boundaries
        - Add the top level modules for each package. Not internal modules.
        - Think about what the API of each package would be. 
        - Extract `displayGL`/`displayGLFull` out of `Internal.Image` into `gcompose-game` (small but required)

- ⬜ Proper escape / game final-state handling
    - Current status: display works; game state return/escape not implemented
    - Actions:
        - Define API for returning final game state when a game finishes
        - Add tests or example demonstrating escape behavior
