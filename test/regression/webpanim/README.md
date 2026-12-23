# Animated WebP reading and writing (#334)

Loading an animated WebP used to raise a generic `Error decoding WebP`
exception, as the simple decoding functions of libwebp do not support
animations. Animations are now decoded with the `WebPAnimDecoder` API of
libwebpdemux (unit `libwebpdemux`) and encoded with the `WebPAnimEncoder` API
of libwebpmux (unit `libwebpmux`). These are separate libraries, loaded only
when an animated file is read or written. On Windows, the DLL provided in the
`libwebp` folder contains the three of them.

`test_webpanim.lpr` builds a 4x3 animation of 3 frames in memory: each frame is
encoded losslessly with libwebp and its VP8L chunk is wrapped in ANMF chunks,
after the VP8X and ANIM chunks. This avoids binary test data and keeps the
reading test independent from the writer. The frames use offsets, blending,
disposal to background and a semi-transparent pixel. The test checks:

- loading, reference counting and an explicitly missing path of libwebpdemux
  and libwebpmux, and loading both from several threads at the same time;
- animation flag, format detection and canvas size;
- `TBGRAReaderWebP.ReadFrames`: composed frames, delays, loop count, a frame
  limit (including 0) and a stream returning at most 7 bytes per `Read`;
- the standard reader interface, which loads the first frame into a
  `TBGRABitmap` or a generic `TFPMemoryImage`;
- `TBGRAAnimatedGif.LoadFromStream` with the animation and with a still WebP;
- an exception for a truncated animation (libwebpdemux rejects the whole file),
  after which the properties of the reader are reset;
- the FPU exception mask, restored after reading and writing;
- `TBGRAWriterWebP.AnimationWrite`: lossless round trip of frames, delays and
  loop count (finite and infinite), lossy encoding, and exceptions for a frame
  of the wrong size, a loop count or a frame duration out of range;
- the longest frame duration, and identical frames merged by the encoder;
- lossy quality taken into account when libwebp does not set `qmin` and `qmax`,
  as the 1.0.3 DLLs formerly provided for Windows, with a more recent
  libwebpmux;
- `TBGRAAnimatedGif.SaveToStreamAsWebP` and `SaveToStream(..., ifWebP)` with
  frames using offsets, blending and dispose modes, with compression options,
  and a single frame saved as a still image.

It requires the libwebp, libwebpdemux and libwebpmux runtimes and is registered
with the `webp` mode. On Windows, `libwebp/libwebp64.dll` (or
`libwebp/libwebp32.dll`) is used.
