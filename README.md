# peppermill

**peppermill** is a desktop viewer for [SPICE](https://naif.jpl.nasa.gov/naif/) kernels, written in modern Fortran.
It covers what NAIF's command-line [utilities](https://naif.jpl.nasa.gov/naif/utilities.html)
(`brief`, `ckbrief`, `commnt`, `spacit`, `dskbrief`) show, in one window. It also plots coverage and states.

It is built on:

* [PEPPER](https://github.com/jacobwilliams/pepper), a modern, thread-safe replacement for SPICELIB. PEPPER reads the kernels, converts times and evaluates segments.
* [qt-fortran](https://github.com/jacobwilliams/qt-fortran), a Fortran interface to Qt 6. It draws the user interface.

![peppermill](media/screenshot.png)

## Features

* **Open kernels** with *File > Open*, by dropping files on the window, or on the command line.
  You can open several kernels at once.
* **Kernel list:** each kernel with its kind (from `GETFAT`) and the objects it has data for.
  Select an object to see only its segments.
* **Summary:** path, size, architecture, internal file name, DAF summary format, number of segments and comment lines, and overall time span.
  For each object (target, instrument, frame class or body) it shows centers, frames, data types and segment count.
  Coverage is shown as merged intervals, so gaps are visible, as in `brief`.
* **Segments:** a sortable table of every segment's descriptor.
  Select a segment to see its details, including data type, DAF addresses and size.
  It also shows what the data type keeps at the end of the segment:
  * Chebyshev types (SPK 2, 3, 20; PCK 2, 3): record count, record length and polynomial degree.
  * Interpolating types (SPK 8, 9, 12, 13, 18): number of states, interpolation degree or window size, and step.
  * SPK 1 and 21: number of records. SPK 5: GM.
  * DSK: data class, coordinate system and coordinate bounds.
* **Coverage:** a timeline of all open kernels, one row per object, colored by kernel.
  * Wheel to zoom, drag to pan, double-click (or *View > Fit coverage*) to fit.
  * Hover over a bar to see the segment; click it to select it.
* **Plot** (SPK segments): states sampled from the selected segment with `SPKPVN`, relative to its center and in its frame.
  * You can plot distance, position or velocity components, speed, or the trajectory projected on the X-Y, X-Z or Y-Z plane.
  * In time plots, wheel to zoom and drag to pan; the states are sampled again over the new interval.
* **Comments:** the comment area of binary kernels; the full text of text kernels.
* **Text kernels** are loaded into the kernel pool:
  * a leapseconds kernel turns on UTC times;
  * frame kernels add frame names, and names of bodies and frames are resolved everywhere;
  * SCLK kernels convert the ticks of CK segments to times.
  * **Meta-kernels** open every kernel they list.
* **Times** can be shown in UTC, as a TDB calendar date, as ET seconds, or as a Julian date.

Supported kernels:

| Kernel | What is shown |
|---|---|
| SPK (`.bsp`) | segments, coverage, type details, state plots |
| binary PCK (`.bpc`) | segments, coverage, type details |
| CK (`.bc`) | segments; times after the SCLK and leapseconds kernels are loaded |
| DSK (`.bds`) | segments, coverage, coordinate bounds |
| text kernels, meta-kernels | text; loaded into the kernel pool |

## Building and running

Everything comes from [conda-forge](https://conda-forge.org/) through [pixi](https://pixi.sh). That includes gfortran, fpm, Qt 6, a C++ compiler and Python.

```sh
pixi install              # set up the environment
pixi run kernels          # download sample kernels from NAIF into data/ (not committed)
pixi run build            # build (debug profile)
pixi run start            # run the GUI (optimized build)
pixi run start data/de440s.bsp data/naif0012.tls   # run it with kernels
```

Other tasks:

| Task | |
|---|---|
| `pixi run test` | unit tests (headless). They write an SPK with PEPPER and read it back, and also check the kernels in `data/` when present. |
| `pixi run release` | optimized build, without running it |
| `pixi run start-debug [kernels]` | run the GUI from the debug build (bounds checks, backtraces) |
| `pixi run screenshot [options] [kernels]` | render the window to `media/screenshot.png` without a display |
| `pixi run fmt` | format the sources (fprettify) |
| `pixi run docs` | API documentation with FORD, in `doc/` |
| `pixi run kernels --list` | list the sample kernels |

Command-line options: `peppermill [--screenshot out.png] [--tab N] [--select K:I] [--plot-mode M] [kernel ...]`.

* `--tab N` selects a tab: 0 Summary, 1 Segments, 2 Coverage, 3 Plot, 4 Comments.
* `--select K:I` selects segment I of the K-th kernel.
* `--plot-mode M` picks the plot: 0 distance, 1 position, 2 velocity, 3 speed, 4 to 6 trajectory (X-Y, X-Z, Y-Z).

### How the build works

`fpm` builds everything, including the dependencies and qt-fortran's small C++ part. That C++ part needs the C++ compiler and Qt's include and library paths.
`tools/fpm_qt.py` fetches the dependencies (`fpm update`) if needed, then runs qt-fortran's helper, which passes those settings to fpm.
All the pixi tasks go through it.

PEPPER must be compiled with `-frecursive -ffp-contract=off` (gfortran), and fpm compiles dependencies with the root package's flags.
`fpm.toml` therefore sets them in its `[features]` and `[profiles]`.

## Source layout

| File | Contents |
|---|---|
| `app/main.f90` | the program: command-line options |
| `src/peppermill_app.f90` | the window: widgets, painting of the timeline and plots, slots |
| `src/peppermill_kernels.f90` | kernels and segments read with PEPPER: `GETFAT`, DAF/DAS summaries, comments, type details, coverage, state sampling (no Qt) |
| `src/peppermill_axes.f90` | ticks for value and calendar time axes (no Qt) |
| `src/peppermill_text.f90` | names of bodies and frames, time strings, number formatting |
| `test/test_kernels.f90` | tests |
| `tools/get_kernels.py` | downloads sample kernels from NAIF |

## License

MIT. See [LICENSE](LICENSE).
