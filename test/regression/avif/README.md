# AVIF

`test_avif.lpr` requires libavif with an AV1 encoder and decoder. It generates
its images in memory and checks automatic library loading and unloading,
lossless RGBA and lossy round trips, dimensions, alpha, frame timing and
seeking. It also checks that the floating-point exception mask is unchanged
after successful operations, invalid input and a rejected second frame.

Run from the repository root:

```sh
instantfpc .github/workflows/regression.pas --only=avif/
```
