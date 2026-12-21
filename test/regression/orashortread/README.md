# Short reads in the OpenRaster content check

When the OpenRaster format is registered, `DetectFileFormat` relies on
`TFPReaderOpenRaster.CheckContents` to score ZIP files. Its `InternalCheck`
used a single `Read` for the 4-byte signature, so a seekable stream returning
fewer bytes per call was rejected: without a file extension, a valid ORA file
was detected as `ifUnknown`. The signature is now read until it is complete or
the stream ends, as a short `Read` does not necessarily mean end of file.

`test_orashortread.lpr` creates a small OpenRaster document in memory and reads
it from a stream returning 1, 2, 3, 4 or unlimited bytes per `Read`. It checks
`CheckContents` directly and `DetectFileFormat` without extension, and that the
stream position is restored, even when a read raises after advancing the stream
from a nonzero starting position. A ZIP archive with another mimetype and
truncated input must not be accepted. No GUI or external library is required.

Compile with `-dBGRABITMAP_CORE -Fu../../../bgrabitmap` and use separate build
directories for units and executables (`-FU` and `-FE`). Run the resulting program.
