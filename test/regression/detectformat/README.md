# Short reads in DetectFileFormat (#402)

`DetectFileFormat` reads the signature and other fixed-size fields until the
requested size is reached or the stream ends, as a short `Read` does not
necessarily mean end of file. A `finally` block restores the initial stream
position even if the input is truncated or `Read` raises an exception.
For headerless LazPaint, the detector checks that all six layer fields fit in
the remaining input before reading them.

`test_detectformat.lpr` checks PNG, GIF, WebP, AVIF, JPEG XL and headerless
LazPaint detection with a seekable stream returning 1 to 3 bytes per `Read`,
at position zero and after a prefix. For LazPaint it checks both an exact fit
and a stream one byte too short for the layer fields. It also checks other
truncated input: data shorter than the signature, a signature shorter than
the size reported by the stream (so that reading it fails), and a RIFF header
without the WebP code. Finally, it checks that an exception raised by `Read`
is propagated and the position is still restored. No GUI or external library
is required.

On Linux with FPC 3.2.3, rebuilding the test and its units with `-B -gtttt`
reproduced the failure caused by the old LazPaint check's uninitialized size variable.

Compile with `-dBGRABITMAP_CORE -Fu../../../bgrabitmap` and use separate build
directories for units and executables (`-FU` and `-FE`). Run the resulting program.
