#include "mex.h"
#include <cstdint>
#include <cmath>
#include <cstring>
#include <algorithm>
#include <limits>
#if defined(_OPENMP)
  #include <omp.h>
#endif
#if defined(__AVX2__)
  #include <immintrin.h>
#endif

// ------------------- Core kernels -------------------
template<typename T>
static void reduce_dim1(const T* __restrict A, mwSize M, mwSize N, T* __restrict B)
{
    // Each column is contiguous: parallelize over columns
    #if defined(_OPENMP)
    #pragma omp parallel for schedule(static)
    #endif
    for (mwIndex j = 0; j < (mwIndex)N; ++j)
    {
        const T* col = A + (size_t)j * M;
        T acc = std::numeric_limits<T>::max();

        #if defined(__AVX2__)
        // AVX2 vector reduction across the column
        const size_t vecElems = 32u / sizeof(T);         // elements per 256-bit vector
        size_t i = 0;
        if (M >= vecElems)
        {
            __m256i vacc = _mm256_cmpeq_epi8(_mm256_setzero_si256(), _mm256_setzero_si256()); // all 1s
            const size_t limit = (M / vecElems) * vecElems;
            for (; i < limit; i += vecElems)
            {
                __m256i v = _mm256_loadu_si256((const __m256i*)(col + i));
                vacc = _mm256_and_si256(vacc, v);
            }
            alignas(32) unsigned char tmp[32];
            _mm256_storeu_si256((__m256i*)tmp, vacc);
            const T* t = reinterpret_cast<const T*>(tmp);
            const size_t K = 32u / sizeof(T);
            T vpart = std::numeric_limits<T>::max();
            for (size_t k=0; k<K; ++k) vpart &= t[k];
            acc &= vpart;
        } else {
            size_t i = 0; // fallthrough to tail
            (void)i;
        }
        // tail
        for (mwIndex i_tail = (mwIndex)((M/vecElems)*vecElems); i_tail < (mwIndex)M; ++i_tail)
            acc &= col[i_tail];
        #else
        // Scalar
        for (mwIndex i=0; i<(mwIndex)M; ++i) acc &= col[i];
        #endif

        B[j] = acc;
    }
}

template<typename T>
static void reduce_mid(const T* __restrict A, mwSize P, mwSize K, mwSize Q, T* __restrict B)
{
    // A viewed as [P x K x Q], reduce over K -> B is [P x Q].
    // Work unit = one block of up to BLK contiguous rows of one q; the inner
    // loop over p is contiguous and vectorizes. No hand-made thread chunking.
    // blocks of up to 4096 rows, smaller when there would be too few work
    // units to keep the threads busy (e.g. one short row block, Q = 1)
    mwSize Nth = 1;
    #if defined(_OPENMP)
    Nth = (mwSize)omp_get_max_threads();
    #endif
    mwSize BLK = 4096;
    while (BLK > 64 && ((P + BLK - 1) / BLK) * Q < 4 * Nth) BLK /= 2;
    const mwSize Nblk = (P + BLK - 1) / BLK;
    const long long Nunit = (long long)Nblk * (long long)Q;
    #if defined(_OPENMP)
    #pragma omp parallel for schedule(static)
    #endif
    for (long long u = 0; u < Nunit; ++u)
    {
        const mwSize q  = (mwSize)(u / (long long)Nblk);
        const mwSize p0 = (mwSize)(u % (long long)Nblk) * BLK;
        const mwSize p1 = std::min(P, p0 + BLK);
        T* __restrict b = B + (size_t)q * P;
        for (mwSize p = p0; p < p1; ++p) b[p] = std::numeric_limits<T>::max();
        const T* a = A + (size_t)q * P * K;
        for (mwSize k = 0; k < K; ++k)
        {
            const T* ak = a + (size_t)k * P;
            for (mwSize p = p0; p < p1; ++p) b[p] &= ak[p];
        }
    }
}

template<typename T>
static void reduce_any(const T* A, mwSize P, mwSize K, mwSize Q, T* B)
{
    if (P == 1) reduce_dim1<T>(A, K, Q, B);     // each reduced run is contiguous
    else        reduce_mid<T>(A, P, K, Q, B);
}

// ------------------- Dispatcher -------------------
static void dispatch(const mxArray* A, mwSize dim, mxArray** out)
{
    if (mxIsComplex(A)) mexErrMsgIdAndTxt("bitandArray:type","A must be real.");
    const mxClassID cls = mxGetClassID(A);
    if (cls != mxUINT8_CLASS && cls != mxUINT16_CLASS && cls != mxUINT32_CLASS && cls != mxUINT64_CLASS)
        mexErrMsgIdAndTxt("bitandArray:type","A must be uint8/uint16/uint32/uint64.");

    const mwSize Nd = mxGetNumberOfDimensions(A);
    const mwSize* dims = mxGetDimensions(A);

    // Dim beyond the number of dimensions: the operation along a singleton
    // dimension returns the array itself (as MATLAB's bitor/any do)
    if (dim > Nd) { *out = mxDuplicateArray(A); return; }

    // A viewed as [P x K x Q], K = size along Dim
    mwSize P = 1, Q = 1;
    for (mwSize d = 0; d < dim - 1; ++d) P *= dims[d];
    const mwSize K = dims[dim - 1];
    for (mwSize d = dim; d < Nd; ++d) Q *= dims[d];

    mwSize* odims = (mwSize*)mxMalloc(Nd * sizeof(mwSize));
    for (mwSize d = 0; d < Nd; ++d) odims[d] = dims[d];
    odims[dim - 1] = 1;
    *out = mxCreateNumericArray(Nd, odims, cls, mxREAL);
    mxFree(odims);

    const size_t Nout = (size_t)P * Q;
    if (Nout == 0) return;

    switch (cls)
    {
        case mxUINT8_CLASS:  { uint8_T*  b = (uint8_T*) mxGetData(*out); if (K==0) std::fill_n(b, Nout, std::numeric_limits<uint8_T>::max()); else reduce_any<uint8_T> ((const uint8_T*) mxGetData(A), P, K, Q, b); break; }
        case mxUINT16_CLASS: { uint16_T* b = (uint16_T*)mxGetData(*out); if (K==0) std::fill_n(b, Nout, std::numeric_limits<uint16_T>::max()); else reduce_any<uint16_T>((const uint16_T*)mxGetData(A), P, K, Q, b); break; }
        case mxUINT32_CLASS: { uint32_T* b = (uint32_T*)mxGetData(*out); if (K==0) std::fill_n(b, Nout, std::numeric_limits<uint32_T>::max()); else reduce_any<uint32_T>((const uint32_T*)mxGetData(A), P, K, Q, b); break; }
        case mxUINT64_CLASS: { uint64_T* b = (uint64_T*)mxGetData(*out); if (K==0) std::fill_n(b, Nout, std::numeric_limits<uint64_T>::max()); else reduce_any<uint64_T>((const uint64_T*)mxGetData(A), P, K, Q, b); break; }
        default: break;
    }
}

// ------------------- MEX entry -------------------
void mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    if (nrhs != 2)
        mexErrMsgIdAndTxt("bitandArray:usage","Usage: B = bitandArray(A, Dim);");
    if (nlhs > 1)
        mexErrMsgIdAndTxt("bitandArray:usage","One output only.");

    const mxArray* A = prhs[0];
    if (!mxIsNumeric(prhs[1]) || mxIsComplex(prhs[1]) || mxGetNumberOfElements(prhs[1])!=1)
        mexErrMsgIdAndTxt("bitandArray:dim","Dim must be a real positive integer scalar.");
    const double d = mxGetScalar(prhs[1]);
    if (!(d >= 1) || d != std::floor(d) || d > 1e9)
        mexErrMsgIdAndTxt("bitandArray:dim","Dim must be a real positive integer scalar.");

    dispatch(A, (mwSize)d, &plhs[0]);
}
