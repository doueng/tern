# editor

Investigation of Tern, a Doom-style editor written in Zig and configured in
fastbb (T252). Nothing here is the editor yet.

    docs/design.html          the design: data structures, the benchmark,
                              the zero-copy architecture, Doom mapping, plan
    spikes/buffers/bench.zig  gap buffer, persistent piece tree, persistent rope
    spikes/buffers/results.edn  medians of 3 runs, 28 November 2026

## The spike

    cd spikes/buffers
    guix shell zig@0.15 -- zig build-exe -OReleaseFast bench.zig
    guix shell zig@0.15 -- zig build-exe -OReleaseSafe bench.zig -femit-bin=bench-safe
    ./bench gen /tmp/editor-spike
    ./bench-safe piece /tmp/editor-spike/1mb.txt verify   # check against a plain array
    taskset -c 6 ./bench piece /tmp/editor-spike/100mb.txt
