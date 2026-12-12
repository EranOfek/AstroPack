#include "mex.h"
#include <algorithm>
#include <cmath>
#include <omp.h>
#include <cstdint>
#include <cctype>
#include <limits>

#define DIR_IF_FOUND_DEFAULT     -1
#define DIR_IF_NOT_FOUND_DEFAULT  2
#define CHECK_IF_INPUT_SORTED_DEFAULT 0

// =====================================================
// Utility
// =====================================================

template<typename T>
bool isSorted(const T* data, mwSize N)
{
    for (mwSize i = 1; i < N; ++i)
        if (data[i] < data[i-1])
            return false;
    return true;
}

// Read an option given either as a number or as one of its documented names.
// Names: Pairs[k].name -> Pairs[k].value. Errors on anything else.
struct OptName { const char* name; double value; };

static double parseOption(const mxArray* A, const OptName* Pairs, int Npairs, const char* ArgName)
{
    if (mxIsChar(A))
    {
        char buf[16];
        if (mxGetString(A, buf, sizeof(buf)) == 0)
        {
            for (int k = 0; k < Npairs; ++k)
            {
                const char* p = Pairs[k].name; const char* q = buf;
                while (*p && *q && std::tolower((unsigned char)*q) == *p) { ++p; ++q; }
                if (*p == 0 && *q == 0)
                    return Pairs[k].value;
            }
        }
        mexErrMsgIdAndTxt("binarySearch:option", "Unknown %s option.", ArgName);
    }
    if (!mxIsNumeric(A) || mxIsComplex(A) || mxGetNumberOfElements(A) != 1)
        mexErrMsgIdAndTxt("binarySearch:option", "%s must be a scalar or a string.", ArgName);
    double v = mxGetScalar(A);
    for (int k = 0; k < Npairs; ++k)
        if (v == Pairs[k].value)
            return v;
    mexErrMsgIdAndTxt("binarySearch:option", "Unknown %s value.", ArgName);
    return 0.0;
}

// =====================================================
// Core Search
// =====================================================

template<typename T>
double searchOne(
    const T* data,
    mwSize N,
    T item,
    double dirIfFound,
    double dirIfNotFound)
{
    if (N == 0)
        return 0.0;

    // a NaN target has no position (NaN in double output, 0 in uint32 output)
    if (item != item)
        return std::numeric_limits<double>::quiet_NaN();

    const T* begin = data;
    const T* end   = data + N;

    const T* it = std::lower_bound(begin, end, item);
    bool found = (it != end && *it == item);

    // FOUND
    if (found)
    {
        if (dirIfFound == -1)
            while (it != begin && *(it-1) == item)
                --it;
        else if (dirIfFound == 1)
        {
            const T* it2 = it;
            while ((it2+1) != end && *(it2+1) == item)
                ++it2;
            it = it2;
        }

        return static_cast<double>((it - begin) + 1);
    }

    // NOT FOUND
    mwSize idxUp   = (it != end) ? (it - begin) : N;
    mwSize idxDown = (it != begin) ? (idxUp - 1) : 0;

    if (dirIfNotFound == 0)
        return 0.0;

    if (dirIfNotFound == -1)
    {
        if (it == begin) return 1.0;
        return static_cast<double>(idxDown + 1);
    }

    if (dirIfNotFound == 1)
    {
        if (it == end) return static_cast<double>(N);
        return static_cast<double>(idxUp + 1);
    }

    if (dirIfNotFound == 2)
    {
        if (it == begin) return 1.0;
        if (it == end)   return static_cast<double>(N);

        T upVal   = data[idxUp];
        T downVal = data[idxDown];

        if (std::abs(upVal - item) < std::abs(item - downVal))
            return static_cast<double>(idxUp + 1);
        else
            return static_cast<double>(idxDown + 1);
    }

    if (dirIfNotFound == 0.5)
    {
        if (it == begin) return 1.0;
        if (it == end)   return static_cast<double>(N);

        T upVal   = data[idxUp];
        T downVal = data[idxDown];
        T denom   = upVal - downVal;

        if (denom == 0)
            return static_cast<double>(idxDown + 1);

        double frac =
            static_cast<double>(item - downVal) /
            static_cast<double>(denom);

        return static_cast<double>(idxDown + 1) + frac;
    }

    return 0.0;
}

// =====================================================
// MEX ENTRY
// =====================================================

void mexFunction(
    int nlhs,
    mxArray* plhs[],
    int nrhs,
    const mxArray* prhs[])
{
    if (nrhs < 2)
        mexErrMsgTxt("At least 2 inputs required.");
    if (nrhs > 6)
        mexErrMsgTxt("Maximum 6 inputs allowed.");

    const mxArray* dataArg  = prhs[0];
    const mxArray* itemsArg = prhs[1];

    // only double and single are read correctly (other classes were read as float)
    if (!(mxIsDouble(dataArg) || mxIsSingle(dataArg)) || mxIsComplex(dataArg) || mxIsEmpty(dataArg))
        mexErrMsgTxt("Data must be a non-empty real double or single vector.");

    if (!(mxIsDouble(itemsArg) || mxIsSingle(itemsArg)) || mxIsComplex(itemsArg))
        mexErrMsgTxt("Items must be real double or single.");

    mwSize N      = mxGetNumberOfElements(dataArg);
    mwSize nItems = mxGetNumberOfElements(itemsArg);

    bool dataIsDouble  = mxIsDouble(dataArg);
    bool itemsIsDouble = mxIsDouble(itemsArg);

    double dirIfFound    = DIR_IF_FOUND_DEFAULT;
    double dirIfNotFound = DIR_IF_NOT_FOUND_DEFAULT;
    bool checkSorted     = CHECK_IF_INPUT_SORTED_DEFAULT;
    bool outputAsDouble  = true;   // NEW DEFAULT

    static const OptName FoundNames[]    = { {"first",-1}, {"any",0}, {"last",1} };
    static const OptName NotFoundNames[] = { {"exact",0}, {"down",-1}, {"up",1}, {"closest",2}, {"frac",0.5} };

    if (nrhs >= 3 && !mxIsEmpty(prhs[2]))
        dirIfFound = parseOption(prhs[2], FoundNames, 3, "DirIfFound");

    if (nrhs >= 4 && !mxIsEmpty(prhs[3]))
        dirIfNotFound = parseOption(prhs[3], NotFoundNames, 5, "DirNotFound");

    if (nrhs >= 5 && !mxIsEmpty(prhs[4]))
        checkSorted = (mxGetScalar(prhs[4]) != 0);

    if (nrhs == 6 && !mxIsEmpty(prhs[5]))
        outputAsDouble = (mxGetScalar(prhs[5]) != 0);

    // fractional mode must return double
    if (dirIfNotFound == 0.5)
        outputAsDouble = true;

    // checked here: MEX API calls are not allowed inside the OpenMP loops
    if (!outputAsDouble && (double)N > 4294967295.0)
        mexErrMsgTxt("Index exceeds uint32 range.");

    // ========================================
    // Create output
    // ========================================

    if (outputAsDouble)
        plhs[0] = mxCreateDoubleMatrix(mxGetM(itemsArg), mxGetN(itemsArg), mxREAL);
    else
        plhs[0] = mxCreateNumericMatrix(mxGetM(itemsArg), mxGetN(itemsArg),
                                        mxUINT32_CLASS, mxREAL);

    // ========================================
    // Dispatch
    // ========================================

    if (dataIsDouble)
    {
        const double* data = mxGetPr(dataArg);

        if (checkSorted && !isSorted(data, N))
            mexErrMsgTxt("Data must be sorted.");

        if (outputAsDouble)
        {
            double* out = mxGetPr(plhs[0]);

#pragma omp parallel for schedule(static)
            for (mwSize i = 0; i < nItems; ++i)
            {
                double item = itemsIsDouble ?
                              mxGetPr(itemsArg)[i] :
                              static_cast<double>(
                                static_cast<float*>(mxGetData(itemsArg))[i]);

                out[i] = searchOne(data, N, item,
                                   dirIfFound, dirIfNotFound);
            }
        }
        else
        {
            uint32_T* out =
                static_cast<uint32_T*>(mxGetData(plhs[0]));

#pragma omp parallel for schedule(static)
            for (mwSize i = 0; i < nItems; ++i)
            {
                double item = itemsIsDouble ?
                              mxGetPr(itemsArg)[i] :
                              static_cast<double>(
                                static_cast<float*>(mxGetData(itemsArg))[i]);

                double result =
                    searchOne(data, N, item,
                              dirIfFound, dirIfNotFound);

                if (!(result > 0)) result = 0;   // also NaN -> 0

                out[i] = static_cast<uint32_T>(result);
            }
        }
    }
    else
    {
        const float* data =
            static_cast<float*>(mxGetData(dataArg));

        if (checkSorted && !isSorted(data, N))
            mexErrMsgTxt("Data must be sorted.");

        if (outputAsDouble)
        {
            double* out = mxGetPr(plhs[0]);

#pragma omp parallel for schedule(static)
            for (mwSize i = 0; i < nItems; ++i)
            {
                float item = itemsIsDouble ?
                             static_cast<float>(mxGetPr(itemsArg)[i]) :
                             static_cast<float*>(
                               mxGetData(itemsArg))[i];

                out[i] = searchOne(data, N, item,
                                   dirIfFound, dirIfNotFound);
            }
        }
        else
        {
            uint32_T* out =
                static_cast<uint32_T*>(mxGetData(plhs[0]));

#pragma omp parallel for schedule(static)
            for (mwSize i = 0; i < nItems; ++i)
            {
                float item = itemsIsDouble ?
                             static_cast<float>(mxGetPr(itemsArg)[i]) :
                             static_cast<float*>(
                               mxGetData(itemsArg))[i];

                double result =
                    searchOne(data, N, item,
                              dirIfFound, dirIfNotFound);

                if (!(result > 0)) result = 0;   // also NaN -> 0

                out[i] = static_cast<uint32_T>(result);
            }
        }
    }
}
