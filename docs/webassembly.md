# WebAssembly (experimental)

Luma applications using the Raylib driver can be compiled to WebAssembly using ocaml-emcc.

## Prerequisites

- raylib-ocaml 2.4.0 or later
- Emscripten SDK
- ocaml-emcc installed in the project's opam switch
- emcc installed and in your path ([instructions](https://emscripten.org/docs/getting_started/downloads.html)).

```bash
opam install ocaml-emcc
```

## Building

```bash
ocaml-emcc build game.html \
  --exe bin/game \
  --threads \
  -- \
  --preload-file assets@/assets \
  -sPROXY_TO_PTHREAD=0 \
  -sPTHREAD_POOL_SIZE=4
```

Replace bin/game with the path to your executable target, without the .exe extension.

| Option    | Purpose |
|-----------|---------|
| --threads | Enables background IO workers |
| --preload-file | Packages assets into Emscripten's virtual filesystem |
| -sPROXY_TO_PTHREAD=0 | Keeps Raylib on the browser's main thread |
| -sPTHREAD_POOL_SIZE=4 | Preallocates browser workers |


### Building a Luma example

From the project root:

```bash
ocaml-emcc build sprite_movement.html \
  --exe examples/3-sprite_movement/sprite_movement \
  --threads \
  -- \
  --preload-file examples/assets@/assets \
  -sPROXY_TO_PTHREAD=0 \
  -sPTHREAD_POOL_SIZE=4
```

Build output is written to the directory specified by the output path (e.g. dist/web/game.html). Executable and source asset paths remain relative to the working directory.

The --preload-file assets@/assets argument packages the local assets directory into Emscripten's virtual filesystem at /assets. Ensure any custom Luma asset path resolver matches this location.

Assets are distributed through the generated .data file.

### Running Locally

This simple script can be used in development. It configures the Cross Origin Opener Policy (COOP) and Cross Origin Embedder Policy (COEP) headers which enables cross origin isolation, permitting access to SharedBufferArray. [See pthreads support for more details](https://emscripten.org/docs/porting/pthreads.html).

```python
from http.server import ThreadingHTTPServer, SimpleHTTPRequestHandler

class Handler(SimpleHTTPRequestHandler):
    def end_headers(self):
        self.send_header(
            "Cross-Origin-Opener-Policy", "same-origin"
        )
        self.send_header(
            "Cross-Origin-Embedder-Policy", "require-corp"
        )
        super().end_headers()

ThreadingHTTPServer(
    ("127.0.0.1", 8000), Handler
).serve_forever()
```
