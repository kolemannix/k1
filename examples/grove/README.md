# The Grove

A shared SVG arboretum served by one K1 process. SQLite stores the forest. Datastar delivers changes to every open tab.

## Run locally

With a K1 installation matching this checkout, run `just` in this directory. Without Just, use

```sh
k1 build --optimize .
./.k1-out/grove
```

If your installed K1 predates enum reflection via `members`, use the compiler built in this checkout from the Grove directory with `K1_HOME="$(cd ../.. && pwd)" ../../target/debug/k1 build --optimize .`.

Open [The Grove](http://127.0.0.1:3141/) and use **Second tab**. Tile the two views side by side. Each page gets a fresh visitor ID. Move your pointer over the trees to see your cursor in the other view.

The default database is `grove.sqlite` in the working directory. To try a separate world, run `./.k1-out/grove -port=3142 -db=/tmp/grove-demo.sqlite`. The server binds to loopback. CSS, the HTML template, the schema, and Datastar are embedded at build time. Rebuild after changing them.

## Try it

- Plant in a clearing. Both views gain one tree and update the same species count. Hover a tree to see its botanical name and current stage. Click a species in the census to highlight it locally.
- Click a tree or drag across the grove to make it rain. Each shower covers an 85-unit radius. Try watering the same spot from the other tab within three seconds. SQLite applies the cooldown separately to every tree.
- Rain advances young trees by up to eight seconds and gives every watered tree another 20 seconds of life. Watch the bare branches of a dormant ginkgo grow golden leaves again.
- Leave both views open. A server clock replaces about seven or eight woodland trees each second. Replacements grow near the previous tree, preserving the groves and open ground. Up to 300 visitor trees can grow alongside the 1,000 natural trees.

## Lifecycle

| Age without watering | Appearance |
| --- | --- |
| 0–5 seconds | Sapling |
| 5–25 seconds | Growing canopy |
| 25–90 seconds | Mature foliage |
| 90–120 seconds | Autumn colors and thinning leaves |
| 120–135 seconds | Dormant branches, then a fade in the final five seconds |

Watering extends the mature stage and can take older trees back to it. Natural replacements inherit the species of their predecessors. Visitor trees leave a clearing and their planting remains in the lifetime totals. On restart, SQLite catches up on elapsed time while preserving the staggered ages of the woodland. [The second migration](schema/002_woodland_cycle.sql) applies the new lifetime to existing visitor trees and starts the original woodland at different ages.

## Reading the strip

SQL measures elapsed database calls for the latest page or successful grove change, including row decoding. Render measures K1 generation of the dynamic markup before transport, excluding initial SVG definition generation, page assembly, compression and browser paint. Round trip measures a browser heartbeat through receipt of the Datastar response every four seconds. It includes browser scheduling, and can spike during first paint or in a background tab. RSS is process resident memory sampled with libuv.

## How it works

- [art.k1](art.k1) draws six species using seeded variations of branching, foliage, scale and orientation. SVG definitions share branches and leaf clusters across specimens. Growth scales each tree about its trunk.
- [forest.k1](forest.k1) uses dbx to check queries against [the schema](schema/001_init.sql). The database trigger keeps lifetime counts after visitor trees expire.
- [app.k1](app.k1) serializes state changes and broadcasts ordered server-sent events through K1's pub/sub bus. An initial page contains the current forest. A clock thread advances the forest every second with or without visitors. Connected tabs receive changes to individual trees. A revision mismatch queues a full refresh on the next tick.
- [presence.k1](presence.k1) tracks up to 256 transient visitors. A tab is forgotten after 12 seconds without a pointer event or pulse. K1 uses the pointer position, buttons and tree ID to distinguish clicking from dragging and to pace showers.
- [view.k1](view.k1) caches the SVG definitions and renders updates, including SQL, render time and RSS. [The template](assets/grove.html) contains all the Datastar expressions. Pointer events and heartbeats post JSON to `/input` and `/pulse`. Hover, species highlighting and round-trip timing stay local to each tab. CSS animates visitor growth, rain and temporary feedback. Woodland growth advances in steps to keep the dense canopy from repainting continuously. There is no separate application script or canvas.

## Outyear reuse inventory

Copied from the local Outyear checkout on December 17, 2026. Its HEAD was `893c65dd458f8306312d412ab07ca659528e6e77`. Both dbx source files had uncommitted changes there. The digests below identify the actual copies.

| Outyear source | Grove destination | SHA-256 |
|---|---|---|
| `deps/dbx/build.k1` | Same path | `9dbbfc71c66419d0b8d8f17d2e8cc629ab1b4c87cbfe20667103ff5a9bd1ff40` |
| `deps/dbx/dbx.k1` | Same path | `5d1677214536c42cb173194d67301607b6c1cde8a554140d28677cf9ed301cab` |
| `deps/dbx/migrate.k1` | Same path | `dc6697734a4887b4a54c56b66f2cd7799a42f5c0a52b0146cd984ff21425b1b7` |
| `wren/assets/datastar-1.0.4.js` | `assets/datastar-1.0.4.js` | `727844adfc825ee651fb93c544a2a739986f9a21820a94524b35f0cac470cf91` |

**Share dbx first.** Keep schema checking, bound queries, migrations and their existing Outyear tests together as a standalone K1 library. Replace the local build dependency once both applications consume the same version.

**Share the Datastar transport next.** Wren's patch formatting in `wren/serve.k1` and Grove's small helpers in `app.k1` overlap. A common module could own the pinned bundle, element and signal framing, namespaces, modes, selectors and multiline escaping. Grove currently emits single-line fragments. Keep one SVG root per patch with this bundle. Its SVG parser moves nodes out of a live child list and skips alternating siblings.

The HTTP server, routing, stream adapters, pub/sub, libuv and SQLite bindings already come from K1. Grove uses its own ephemeral visitors and targeted SVG patches. No Wren tenant, account or session code was copied.
