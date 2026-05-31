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

- ⬜ Proper escape / game final-state handling
    - Current status: display works; game state return/escape not implemented
    - Actions:
        - Define API for returning final game state when a game finishes
        - Add tests or example demonstrating escape behavior
