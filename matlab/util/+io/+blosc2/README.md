# io.blosc2 - read and write Blosc2 array files

`io.blosc2.write1` and `io.blosc2.read1` write and read numeric arrays as Blosc2 NDArray files (`.b2nd`), with a
FITS header and additional arrays (e.g. a mask and a PSF) in the file's metadata.

Blosc2 packs an array losslessly, block by block: bit or byte reordering ("bitshuffle", "shuffle"), then `lz4` or `zstd`. Blocks that
are all zero take almost no space, and unpacking is fast (a few ms for a 1726 x 1726 image).

```matlab
io.blosc2.write1('pair.b2nd', D, 'Header',H, 'Extra',struct('MASK',Mask,'PSF',PSF));   % D: any numeric class
[D, H, Extra] = io.blosc2.read1('pair.b2nd');           % H: 3-column cell {key, value, comment}; Extra.MASK, Extra.PSF
[D, Text]     = io.blosc2.read1('pair.b2nd', 'HeaderType','char');
Bytes = io.blosc2.write1('', D);                         % the file's bytes, nothing written
D = io.blosc2.read1(Bytes);                              % from bytes in memory
```

- **Types:** single, double, (u)int8/16/32/64 and logical, 2-D or N-D (up to 16 dimensions).
- **Orientation:** a MATLAB array of size [N1 N2] is stored with shape (N1, N2) in C order, so `Image(Y,X)` in
  MATLAB is `image[y, x]` in numpy, as with FITS files read by astropy.
- **Metadata:** the FITS header is the variable-length metadata entry `FITS_HEADER` (80-character cards ending
  with `END`, a msgpack string). Each additional array is a complete Blosc2 frame in the entry of its name (msgpack
  binary). Other strings can be added with `'Meta'`.
- **Defaults:** `lz4`, level 5, bitshuffle, chunks 256 x 256, blocks 64 x 64, one thread (use one thread inside
  parfor workers).
- By default `read1` reads the whole file with `fread` and then unpacks it (`'ReadWhole',true`). Over the network
  this is faster than letting the library read the file in many small pieces.

## Python

```python
import blosc2
from astropy.io import fits
a = blosc2.open('pair.b2nd')
D = a[:]                                                          # numpy array, D[y, x]
H = fits.Header.fromstring(a.schunk.vlmeta['FITS_HEADER'])
Mask = blosc2.ndarray_from_cframe(a.schunk.vlmeta['MASK'])[:]

# writing a file that io.blosc2.read1 reads
b = blosc2.asarray(D, urlpath='out.b2nd', mode='w',
                   cparams=blosc2.CParams(codec=blosc2.Codec.LZ4, clevel=5, filters=[blosc2.Filter.BITSHUFFLE]))
b.schunk.vlmeta['FITS_HEADER'] = H.tostring()
b.schunk.vlmeta['MASK'] = blosc2.asarray(Mask).to_cframe()
```

## PipelineII pair products

`pipeline.last.transients.saveProducts` writes, for each (New, Ref) pair, the Image (D, with its header) and the
Mask as `.b2nd` and the PSF as FITS. The REFID is the part of the FieldID after the last '.' (issue #1580):

```
LAST.01.02.01_20260809.180951.212_clear_1626.N2.227696_000_001_001_sci_coadd.zogyD_Image_1.b2nd
LAST.01.02.01_20260809.180951.212_clear_1626.N2.227696_000_001_001_sci_coadd.zogyD_Mask_1.b2nd
LAST.01.02.01_20260809.180951.212_clear_1626.N2.227696_000_001_001_sci_coadd.zogyD_PSF_1.fits
```

```matlab
[AI, T] = pipeline.last.transients.readProducts(NewCoaddFile);   % all pairs of a New: AstroImage array + table
io.blosc2.toFITS(ImageFile);                                       % the same name with .fits, header included
```

```python
import glob, blosc2
from astropy.io import fits
for f in sorted(glob.glob('LAST.01.02.01_20260809.180951.212_clear_1626.N2.*_000_001_001_sci_coadd.zogyD_Image_1.b2nd')):
    a = blosc2.open(f)
    D = a[:]
    H = fits.Header.fromstring(a.schunk.vlmeta['FITS_HEADER'])
    Mask = blosc2.open(f.replace('_Image_1.b2nd', '_Mask_1.b2nd'))[:]
    PSF = fits.getdata(f.replace('_Image_1.b2nd', '_PSF_1.fits'))
    print(H['REFID'], D.shape, Mask.dtype)
```

## Building the MEX file

`+mex/mex_blosc2.mexa64` (both directions in one file) is linked statically with the C-Blosc2 library (BSD-3
license), so it needs nothing at run time. A MEX file runs with the MATLAB release it was built with and newer ones,
and with the C library (glibc) it was linked against and newer ones. The file in the repository is built with
MATLAB R2020b and a compiler that targets glibc 2.17, so it runs on the LAST nodes (R2020b, Ubuntu 20.04) and on
newer machines (R2026a, Ubuntu 24.04).

Recipe (C-Blosc2 v3.9.2; conda-forge compiler with an old-glibc sysroot):

```bash
conda create -p ~/b2build -c conda-forge gcc_linux-64 "sysroot_linux-64=2.17" cmake make
git clone --depth 1 --branch v3.9.2 https://github.com/Blosc/c-blosc2.git src
PATH=~/b2build/bin:$PATH cmake -S src -B build -DCMAKE_C_COMPILER=~/b2build/bin/x86_64-conda-linux-gnu-gcc \
    -DCMAKE_BUILD_TYPE=Release -DCMAKE_POSITION_INDEPENDENT_CODE=ON -DBUILD_SHARED=OFF -DBUILD_TESTS=OFF \
    -DBUILD_FUZZERS=OFF -DBUILD_BENCHMARKS=OFF -DBUILD_EXAMPLES=OFF -DCMAKE_INSTALL_PREFIX=$PWD/install
PATH=~/b2build/bin:$PATH cmake --build build -j 8 && cmake --install build
```

then, in MATLAB R2020b:

```matlab
io.blosc2.mex.build('<dir>/install', 'Compiler','<home>/b2build/bin/x86_64-conda-linux-gnu-gcc')
```

Check: `objdump -T mex_blosc2.mexa64 | grep -o 'GLIBC_[0-9.]*' | sort -uV | tail -1` must not exceed the oldest
machine's glibc (Ubuntu 20.04: 2.31).

The MEX file locks itself in memory once used (`mexLock`): C-Blosc2 creates per-thread data whose destructor lives
in the MEX file, and MATLAB crashed at exit when the file had been unloaded.
