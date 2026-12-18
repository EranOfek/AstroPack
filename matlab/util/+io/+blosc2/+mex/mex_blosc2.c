/* mex_blosc2.c - pack and unpack N-D numeric arrays as Blosc2 NDArray frames (.b2nd files), with variable-length
 * metadata.  Called by io.blosc2.write1 and io.blosc2.read1; one MEX file holds both directions, so that the
 * C-Blosc2 library state (blosc2_init, its thread data) exists once in the MATLAB process.
 *
 *   Bytes = mex_blosc2('encode', Data, Shape, Chunks, Blocks, Dtype, Codec, CLevel, Filter, NThreads, Names, Values)
 *     Data   - numeric or logical array, whose memory holds the array in C (row-major) order.
 *     Shape, Chunks, Blocks - double vectors, C order (slowest index first), same length (1..16).
 *     Dtype  - NumPy dtype string, e.g. '<f4', '<u4', '|b1'.
 *     Codec  - 'lz4', 'lz4hc', 'zstd', 'zlib' or 'blosclz'.   CLevel - 0..9.
 *     Filter - 'shuffle', 'bitshuffle' or 'none'.             NThreads - compression threads.
 *     Names, Values - cell arrays of the variable-length metadata: a char value is stored as a msgpack string,
 *            a uint8 value as msgpack binary (as python-blosc2 stores str and bytes).
 *     Bytes  - uint8 column, the whole frame (the content of a .b2nd file).
 *
 *   [Data, Dtype, Names, Values] = mex_blosc2('decode', Source, NThreads)
 *     Source - file name, or uint8 vector holding the whole frame.
 *     Data   - array of the class of the dtype, of size fliplr(Shape) (C order in memory); 1-D -> row.
 *     Names, Values - the variable-length metadata: msgpack strings -> char, msgpack binary -> uint8 column,
 *            anything else -> its raw bytes (uint8 column).  Only read when nargout > 2.
 *
 * Build: io.blosc2.mex.build (links C-Blosc2 statically; see ../README.md).
 * Author: Dana Kovaleva (Dec 2026) */
#include "mex.h"
#include <string.h>
#include <stdlib.h>
#include "blosc2.h"
#include "b2nd.h"

static int Initialized = 0;
static void cleanup(void) { if (Initialized) { blosc2_destroy(); Initialized = 0; } }

static void init(void)
{
    /* blosc2 creates per-thread data whose destructor lives in this MEX file: keep the file loaded (mexLock), so
       the destructor still exists when MATLAB's threads exit (otherwise MATLAB R2026a crashes at exit) */
    if (!Initialized) { blosc2_init(); Initialized = 1; mexLock(); mexAtExit(cleanup); }
}

/* ---- class <-> NumPy dtype ---- */
static mxClassID dtypeToClass(const char *Dtype, int32_t Typesize)
{
    char Kind;
    int Size;
    if (Dtype == NULL) {
        /* frames without a dtype: only the type size is known */
        switch (Typesize) {
            case 1: return mxUINT8_CLASS;
            case 2: return mxUINT16_CLASS;
            case 4: return mxSINGLE_CLASS;
            case 8: return mxDOUBLE_CLASS;
            default: return mxUNKNOWN_CLASS;
        }
    }
    if (Dtype[0] == '>' && Dtype[2] != '1')
        mexErrMsgIdAndTxt("io:blosc2:dtype", "big-endian dtype '%s' is not supported", Dtype);
    if (Dtype[0] == '<' || Dtype[0] == '>' || Dtype[0] == '|' || Dtype[0] == '=') Dtype++;
    Kind = Dtype[0];
    Size = atoi(Dtype + 1);
    switch (Kind) {
        case 'f': return Size == 4 ? mxSINGLE_CLASS : (Size == 8 ? mxDOUBLE_CLASS : mxUNKNOWN_CLASS);
        case 'i': return Size == 1 ? mxINT8_CLASS : Size == 2 ? mxINT16_CLASS : Size == 4 ? mxINT32_CLASS :
                         Size == 8 ? mxINT64_CLASS : mxUNKNOWN_CLASS;
        case 'u': return Size == 1 ? mxUINT8_CLASS : Size == 2 ? mxUINT16_CLASS : Size == 4 ? mxUINT32_CLASS :
                         Size == 8 ? mxUINT64_CLASS : mxUNKNOWN_CLASS;
        case 'b': return Size == 1 ? mxLOGICAL_CLASS : mxUNKNOWN_CLASS;
        default:  return mxUNKNOWN_CLASS;
    }
}

/* ---- msgpack (only what vlmeta needs) ---- */
static uint8_t *msgpackPack(const uint8_t *Data, size_t N, int IsString, int32_t *OutLen)
{
    uint8_t *P = (uint8_t *)mxMalloc(N + 5);
    size_t Off;
    if (IsString && N < 32)    { P[0] = (uint8_t)(0xA0 | N); Off = 1; }
    else if (N < 256)          { P[0] = IsString ? 0xD9 : 0xC4; P[1] = (uint8_t)N; Off = 2; }
    else if (N < 65536)        { P[0] = IsString ? 0xDA : 0xC5; P[1] = (uint8_t)(N >> 8); P[2] = (uint8_t)N; Off = 3; }
    else { P[0] = IsString ? 0xDB : 0xC6; P[1] = (uint8_t)(N >> 24); P[2] = (uint8_t)(N >> 16); P[3] = (uint8_t)(N >> 8);
           P[4] = (uint8_t)N; Off = 5; }
    if (N > 0) memcpy(P + Off, Data, N);
    *OutLen = (int32_t)(N + Off);
    return P;
}

static mxArray *uint8Column(const uint8_t *P, int64_t N)
{
    mxArray *A = mxCreateNumericMatrix((mwSize)N, 1, mxUINT8_CLASS, mxREAL);
    if (N > 0) memcpy(mxGetData(A), P, (size_t)N);
    return A;
}

/* msgpack str -> char, bin -> uint8, other -> raw bytes */
static mxArray *msgpackUnpack(const uint8_t *P, int32_t N)
{
    int64_t Off = -1, Len = 0;
    int IsString = 0;
    if (N >= 1 && (P[0] & 0xE0) == 0xA0)                { Off = 1; Len = P[0] & 0x1F; IsString = 1; }
    else if (N >= 2 && (P[0] == 0xD9 || P[0] == 0xC4)) { Off = 2; Len = P[1]; IsString = P[0] == 0xD9; }
    else if (N >= 3 && (P[0] == 0xDA || P[0] == 0xC5)) { Off = 3; Len = ((int64_t)P[1] << 8) | P[2]; IsString = P[0] == 0xDA; }
    else if (N >= 5 && (P[0] == 0xDB || P[0] == 0xC6)) {
        Off = 5; Len = ((int64_t)P[1] << 24) | ((int64_t)P[2] << 16) | ((int64_t)P[3] << 8) | P[4]; IsString = P[0] == 0xDB; }
    if (Off < 0 || Off + Len > N) return uint8Column(P, N);
    if (IsString) {
        mwSize Dims[2] = {1, (mwSize)Len};
        mxArray *S = mxCreateCharArray(2, Dims);
        mxChar *C = mxGetChars(S);
        int64_t I;
        for (I = 0; I < Len; I++) C[I] = (mxChar)P[Off + I];
        return S;
    }
    return uint8Column(P + Off, Len);
}

static uint8_t codecId(const char *Codec)
{
    if (strcmp(Codec, "lz4") == 0)     return BLOSC_LZ4;
    if (strcmp(Codec, "lz4hc") == 0)   return BLOSC_LZ4HC;
    if (strcmp(Codec, "zstd") == 0)    return BLOSC_ZSTD;
    if (strcmp(Codec, "zlib") == 0)    return BLOSC_ZLIB;
    if (strcmp(Codec, "blosclz") == 0) return BLOSC_BLOSCLZ;
    mexErrMsgIdAndTxt("io:blosc2:codec", "unknown codec '%s'", Codec);
    return 0;
}

static uint8_t filterId(const char *Filter)
{
    if (strcmp(Filter, "shuffle") == 0)    return BLOSC_SHUFFLE;
    if (strcmp(Filter, "bitshuffle") == 0) return BLOSC_BITSHUFFLE;
    if (strcmp(Filter, "none") == 0)       return BLOSC_NOFILTER;
    mexErrMsgIdAndTxt("io:blosc2:filter", "unknown filter '%s'", Filter);
    return 0;
}

static void readDims(const mxArray *A, int Ndim, int64_t *Out, const char *What)
{
    const double *D = mxGetDoubles(A);
    int I;
    if (!mxIsDouble(A) || (int)mxGetNumberOfElements(A) != Ndim)
        mexErrMsgIdAndTxt("io:blosc2:args", "%s must be a double vector with one value per dimension", What);
    for (I = 0; I < Ndim; I++) {
        if (!(D[I] >= 1)) mexErrMsgIdAndTxt("io:blosc2:args", "%s values must be >= 1", What);
        Out[I] = (int64_t)D[I];
    }
}

static void encode(int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[])
{
    const mxArray *Data = prhs[1];
    int Ndim, I, Nmeta;
    int64_t Shape[B2ND_MAX_DIM], Tmp[B2ND_MAX_DIM], Nitems = 1;
    int32_t Chunks[B2ND_MAX_DIM], Blocks[B2ND_MAX_DIM];
    char *Dtype, *Codec, *Filter;
    blosc2_cparams Cp = BLOSC2_CPARAMS_DEFAULTS;
    blosc2_dparams Dp = BLOSC2_DPARAMS_DEFAULTS;
    blosc2_storage St = BLOSC2_STORAGE_DEFAULTS;
    b2nd_context_t *Ctx;
    b2nd_array_t *A = NULL;
    uint8_t *Frame = NULL;
    int64_t FrameLen = 0;
    bool NeedsFree = false;
    int Rc;
    size_t Esize;

    if (nrhs != 12) mexErrMsgIdAndTxt("io:blosc2:args", "encode needs 11 arguments");
    if (!(mxIsNumeric(Data) || mxIsLogical(Data)) || mxIsComplex(Data) || mxIsSparse(Data))
        mexErrMsgIdAndTxt("io:blosc2:args", "Data must be a real, full numeric or logical array");
    Ndim = (int)mxGetNumberOfElements(prhs[2]);
    if (Ndim < 1 || Ndim > B2ND_MAX_DIM) mexErrMsgIdAndTxt("io:blosc2:args", "1 to %d dimensions", B2ND_MAX_DIM);
    readDims(prhs[2], Ndim, Shape, "Shape");
    readDims(prhs[3], Ndim, Tmp, "Chunks");
    for (I = 0; I < Ndim; I++) Chunks[I] = (int32_t)Tmp[I];
    readDims(prhs[4], Ndim, Tmp, "Blocks");
    for (I = 0; I < Ndim; I++) Blocks[I] = (int32_t)Tmp[I];
    for (I = 0; I < Ndim; I++) {
        Nitems *= Shape[I];
        if (Blocks[I] > Chunks[I]) mexErrMsgIdAndTxt("io:blosc2:args", "Blocks must not exceed Chunks");
    }
    if (Nitems != (int64_t)mxGetNumberOfElements(Data))
        mexErrMsgIdAndTxt("io:blosc2:args", "prod(Shape) differs from the number of elements of Data");
    Esize = mxGetElementSize(Data);

    Dtype  = mxArrayToString(prhs[5]);
    Codec  = mxArrayToString(prhs[6]);
    Filter = mxArrayToString(prhs[8]);
    if (Dtype == NULL || Codec == NULL || Filter == NULL) mexErrMsgIdAndTxt("io:blosc2:args", "Dtype, Codec and Filter must be char");

    Cp.compcode = codecId(Codec);
    Cp.clevel   = (uint8_t)mxGetScalar(prhs[7]);
    Cp.typesize = (int32_t)Esize;
    Cp.nthreads = (int16_t)mxGetScalar(prhs[9]);
    for (I = 0; I < BLOSC2_MAX_FILTERS; I++) Cp.filters[I] = BLOSC_NOFILTER;
    Cp.filters[BLOSC2_MAX_FILTERS - 1] = filterId(Filter);
    Dp.nthreads = Cp.nthreads;
    St.contiguous = true;
    St.cparams = &Cp;
    St.dparams = &Dp;

    Ctx = b2nd_create_ctx(&St, (int8_t)Ndim, Shape, Chunks, Blocks, Dtype, DTYPE_NUMPY_FORMAT, NULL, 0);
    mxFree(Dtype); mxFree(Codec); mxFree(Filter);
    if (Ctx == NULL) mexErrMsgIdAndTxt("io:blosc2:encode", "b2nd_create_ctx failed");
    Rc = b2nd_from_cbuffer(Ctx, &A, mxGetData(Data), (int64_t)(Nitems * Esize));
    b2nd_free_ctx(Ctx);
    if (Rc < 0 || A == NULL) mexErrMsgIdAndTxt("io:blosc2:encode", "b2nd_from_cbuffer failed (%d)", Rc);

    /* variable-length metadata */
    if (!mxIsCell(prhs[10]) || !mxIsCell(prhs[11]) || mxGetNumberOfElements(prhs[10]) != mxGetNumberOfElements(prhs[11])) {
        b2nd_free(A);
        mexErrMsgIdAndTxt("io:blosc2:args", "Names and Values must be cell arrays of the same size");
    }
    Nmeta = (int)mxGetNumberOfElements(prhs[10]);
    for (I = 0; I < Nmeta; I++) {
        const mxArray *Nm = mxGetCell(prhs[10], I), *V = mxGetCell(prhs[11], I);
        char *Name = Nm != NULL ? mxArrayToString(Nm) : NULL;
        uint8_t *Packed;
        int32_t PackedLen;
        blosc2_cparams Vp = BLOSC2_CPARAMS_DEFAULTS;
        if (Name == NULL || V == NULL || strlen(Name) > BLOSC2_METALAYER_NAME_MAXLEN || !(mxIsChar(V) || mxIsUint8(V))) {
            b2nd_free(A);
            mexErrMsgIdAndTxt("io:blosc2:args", "metadata %d: name (at most %d characters) and char or uint8 value needed",
                              I + 1, BLOSC2_METALAYER_NAME_MAXLEN);
        }
        if (mxIsChar(V)) {
            char *S = mxArrayToString(V);
            if (S == NULL) { b2nd_free(A); mexErrMsgIdAndTxt("io:blosc2:args", "metadata %s: not a char row", Name); }
            Packed = msgpackPack((const uint8_t *)S, strlen(S), 1, &PackedLen);
            mxFree(S);
            Vp.compcode = BLOSC_LZ4;
            Vp.typesize = 1;
        } else {
            Packed = msgpackPack((const uint8_t *)mxGetData(V), mxGetNumberOfElements(V), 0, &PackedLen);
            Vp.clevel = 0;   /* binary values are usually packed already (e.g. another frame) */
            Vp.typesize = 1;
        }
        Vp.nthreads = 1;
        Rc = blosc2_vlmeta_add(A->sc, Name, Packed, PackedLen, &Vp);
        mxFree(Packed);
        if (Rc < 0) { b2nd_free(A); mexErrMsgIdAndTxt("io:blosc2:encode", "blosc2_vlmeta_add('%s') failed (%d)", Name, Rc); }
        mxFree(Name);
    }

    Rc = b2nd_to_cframe(A, &Frame, &FrameLen, &NeedsFree);
    if (Rc < 0) { b2nd_free(A); mexErrMsgIdAndTxt("io:blosc2:encode", "b2nd_to_cframe failed (%d)", Rc); }
    plhs[0] = uint8Column(Frame, FrameLen);
    if (NeedsFree) free(Frame);
    b2nd_free(A);
    (void)nlhs;
}

static void decode(int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[])
{
    b2nd_array_t *A = NULL;
    int Rc, I;
    int16_t NThreads = 1;
    mxClassID Class;
    mwSize Dims[B2ND_MAX_DIM];
    mwSize Ndims;
    mxArray *Out;

    if (nrhs < 2 || !(mxIsChar(prhs[1]) || mxIsUint8(prhs[1])))
        mexErrMsgIdAndTxt("io:blosc2:args", "decode: a file name or a uint8 vector is needed");
    if (nrhs > 2) NThreads = (int16_t)mxGetScalar(prhs[2]);

    if (mxIsChar(prhs[1])) {
        char *FileName = mxArrayToString(prhs[1]);
        Rc = b2nd_open(FileName, &A);
        mxFree(FileName);
    } else {
        /* the bytes are a contiguous frame; no copy: they stay owned by MATLAB until b2nd_free */
        Rc = b2nd_from_cframe((uint8_t *)mxGetData(prhs[1]), (int64_t)mxGetNumberOfElements(prhs[1]), false, &A);
    }
    if (Rc < 0 || A == NULL) mexErrMsgIdAndTxt("io:blosc2:open", "cannot open the Blosc2 frame (%d)", Rc);

    if (NThreads > 1) {
        blosc2_dparams Dp = BLOSC2_DPARAMS_DEFAULTS;
        Dp.nthreads = NThreads;
        Dp.schunk = A->sc;
        blosc2_free_ctx(A->sc->dctx);
        A->sc->dctx = blosc2_create_dctx(Dp);
    }

    Class = dtypeToClass(A->dtype, A->sc->typesize);
    if (Class == mxUNKNOWN_CLASS) {
        int32_t Ts = A->sc->typesize;
        b2nd_free(A);
        mexErrMsgIdAndTxt("io:blosc2:dtype", "unsupported dtype (type size %d)", Ts);
    }
    /* C order: shape [s1 .. sn], fastest last -> MATLAB [sn .. s1]; 1-D -> row (read1 transposes it) */
    if (A->ndim == 1) { Dims[0] = 1; Dims[1] = (mwSize)A->shape[0]; Ndims = 2; }
    else { for (I = 0; I < A->ndim; I++) Dims[I] = (mwSize)A->shape[A->ndim - 1 - I]; Ndims = (mwSize)A->ndim; }
    if (Class == mxLOGICAL_CLASS) Out = mxCreateLogicalArray(Ndims, Dims);
    else                          Out = mxCreateNumericArray(Ndims, Dims, Class, mxREAL);
    if ((int64_t)mxGetElementSize(Out) != A->sc->typesize) {
        b2nd_free(A); mxDestroyArray(Out);
        mexErrMsgIdAndTxt("io:blosc2:dtype", "dtype and type size disagree");
    }
    Rc = b2nd_to_cbuffer(A, mxGetData(Out), A->nitems * A->sc->typesize);
    if (Rc < 0) { b2nd_free(A); mxDestroyArray(Out); mexErrMsgIdAndTxt("io:blosc2:read", "b2nd_to_cbuffer failed (%d)", Rc); }
    plhs[0] = Out;
    if (nlhs > 1) plhs[1] = mxCreateString(A->dtype != NULL ? A->dtype : "");

    if (nlhs > 2) {
        int N = A->sc->nvlmetalayers;
        char **Names = (char **)mxCalloc(N > 0 ? N : 1, sizeof(char *));
        mxArray *CN, *CV;
        N = N > 0 ? blosc2_vlmeta_get_names(A->sc, Names) : 0;
        CN = mxCreateCellMatrix(1, N);
        CV = mxCreateCellMatrix(1, N);
        for (I = 0; I < N; I++) {
            uint8_t *Content = NULL;
            int32_t Len = 0;
            mxSetCell(CN, I, mxCreateString(Names[I]));
            if (blosc2_vlmeta_get(A->sc, Names[I], &Content, &Len) >= 0 && Content != NULL) {
                mxSetCell(CV, I, msgpackUnpack(Content, Len));
                free(Content);
            } else {
                mxSetCell(CV, I, mxCreateNumericMatrix(0, 1, mxUINT8_CLASS, mxREAL));
            }
        }
        mxFree(Names);
        plhs[2] = CN;
        if (nlhs > 3) plhs[3] = CV; else mxDestroyArray(CV);
    }
    b2nd_free(A);
}

void mexFunction(int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[])
{
    char Cmd[16];
    if (nrhs < 1 || !mxIsChar(prhs[0]) || mxGetString(prhs[0], Cmd, sizeof(Cmd)) != 0)
        mexErrMsgIdAndTxt("io:blosc2:args", "Usage: mex_blosc2('encode', ...) or mex_blosc2('decode', ...)");
    init();
    if (strcmp(Cmd, "encode") == 0)      encode(nlhs, plhs, nrhs, prhs);
    else if (strcmp(Cmd, "decode") == 0) decode(nlhs, plhs, nrhs, prhs);
    else mexErrMsgIdAndTxt("io:blosc2:args", "unknown command '%s'", Cmd);
}
