# Buffered source benchmarking

## Profiling

I used [`samply`](https://github.com/mstange/samply) to profile the `_build/default/bench/bench_load.exe` (moved to `bench/bin/before`) executable built from `bench_load.ml` (using `dune build`) in commit `9a202445d14622fcbb0e9209bb56d3c0af6e2758`. The following command was run:
```bash
samply record --unstable-presymbolicate --save-only \
  -o bench/results/2026-12-10-buffered-source-before.profile.json.gz \
  -- ./bench/bin/before falklands.osm 4745477
```

The results from this profiling can be viewed using:
```bash
samply load bench/results/2026-12-10-buffered-source-before.profile.json.gz
```

It reveals that 36% of the run is spent in `caml_ml_input_char`. It turns out when using a channel as a source, `Xmlm` calls this C function once for every byte in the input channel, which is inefficient as it requires a lock on the channel's mutex (due to OCaml 5 domain safety). I therefore decided to swap to using the `Fun` source so I can buffer the channel myself which will hopefully improve performance.

The buffered parser and option to modify the buffer size used in the parser interface was then implemented in commit `34de54f77a28dc87471d7ec8b8873e9219b3f2d0`.

Versions used for reproducability: OCaml 5.4.1, samply 0.13.1. The `falklands.osm` file is from [Geofabrik](https://download.geofabrik.de/europe/united-kingdom/falklands/falklands-latest.osm.pbf), converted from PBF to XML using Osmium 1.19.1. My `falklands.osm` has sha256 hash `4e1bd22c383752095c4644676458c33e903782ff539ddfb481b92bb9baeebc41`. The benchmarks were run on an plugged-in Apple M5 Pro laptop with 24GB RAM, running Mac OS Golden Gate 27.2.1. The exact versions of packages installed in the switch are in `bench/results/2026-12-10-opam-switch.export`. And to be clear: `before` and `dump-before` binaries come from `9a20244`; `after` and `dump-after` from `34de54f`.

## Correctness

I first changed the `buf_size` parameter to three bytes (arbitrary small number) so I could run my test suite for a quick verification that it seems to work. The test suite only uses small examples but with a buffer size this small we actually get multiple buffer refills in the tests, especially in the QCheck roundtrip ones (see `test/qcheck/test_parser.ml`). All the tests passed.

I then used the `bench_dump.ml` file I wrote earlier on `falklands.osm` for both `bench/bin/dump-before` and `bench/bin/dump-after` executables (generated from `bench_dump.ml` using `dune build` as before), piping the output into `shasum -a 256`. They both gave hash `45e340e16f7d6564f2479b8e0647dd70a6a658298fedee98e6914218275de95c`, confirming that the behaviour is unchanged (at least for this extract).

## Benchmarks

I used [`hyperfine`](https://github.com/sharkdp/hyperfine) 2.0.0 to benchmark the before vs after with the buffered source added, including benchmarking different sizes of the buffer. The following two commands were used to bench the before vs after and the different sizes respectively:

```bash
hyperfine --warmup 2 \
  -n before './bench/bin/before falklands.osm 4745477' \
  -n after './bench/bin/after falklands.osm 4745477 65536' \
  --export-json bench/results/2026-12-10-buffered-source.json
```

```bash
hyperfine --warmup 2 -L size 4096,16384,65536,262144,1048576 \
  'bench/bin/after falklands.osm 4745477 {size}' \
  --export-json bench/results/2026-12-10-buffer-sizes.json
```

The second command comparing sizes gave results I wasn't expecting (smallest buffer size most performant and then slightly decreasing above that), but given how close they were I decided to run the following to check:

```bash
hyperfine --warmup 2 -L size 1048576,262144,65536,16384,4096 --runs 30 \
  'bench/bin/after falklands.osm 4745477 {size}' \
  --export-json bench/results/2026-12-10-buffer-sizes-reversed.json
```

After doing this second run, it became clear that the unexpected results before were just drift (the runs gradually slow down as the machine has been going for longer so later values tested do worse), so **we'll keep the buffer size at 64 KiB**, which matches OCaml channel buffer sizes. To check this drift wasn't affecting the before vs after check, I ran that again with the order reversed, the results of which can be found in `bench/results/2026-12-10-buffered-source-reversed.json`. The results from all of these are committed to the repo in the output files mentioned in the given commands.

This benchmarking shows **the buffered version leads to a 1.5x speed up** either way round you do the benchmark (so accounting for the drift), going from 2.746s mean (± 0.041s) on the `falklands.osm` extract to 1.789s ± 0.014s.

I also ran `samply`, same command as before but to `bench/results/2026-12-10-buffered-source-after.profile.json.gz` and with `.bench/bin/after`. This showed we went from `caml_ml_input_char` **being present in 1003 (36%) samples in the before to 7 (0.4%) in the after trace** (in the after trace it's `caml_ml_input` instead due to the changed method of reading).

N.B. later commits have removed the `buf_size` parameter for a cleaner interface so you need to use the actual commits referenced.