#include <stdint.h>
#include <math.h>
#include <stdio.h>
#include <omp.h>  // Include OpenMP header
#include "mex.h"

#define twothird (2.0/3.0)
#define pi 3.141592653589793238462643383279502884197
#define twopi (2.0 * pi)
#define halfpi (pi / 2.0)
#define inv_halfpi (2.0 / pi)

// ang2pix_nested(Nside, Long[rad], Lat[rad])
// mex CXXFLAGS="\$CXXFLAGS -fopenmp" LDFLAGS="\$LDFLAGS -fopenmp" ang2pix_nested.cpp

#define MAX_NSIDE ((int64_t)1 << 29)

// Spread the lower 32 bits of v to the even bits of a 64-bit integer
// (bit k of v -> bit 2k). Covers ix, iy < 2^29 (Nside up to 2^29).
static int64_t spread_bits64(int64_t v) {
    uint64_t x = (uint64_t)v & 0xFFFFFFFFULL;
    x = (x | (x << 16)) & 0x0000FFFF0000FFFFULL;
    x = (x | (x <<  8)) & 0x00FF00FF00FF00FFULL;
    x = (x | (x <<  4)) & 0x0F0F0F0F0F0F0F0FULL;
    x = (x | (x <<  2)) & 0x3333333333333333ULL;
    x = (x | (x <<  1)) & 0x5555555555555555ULL;
    return (int64_t)x;
}

// Function to convert (ix, iy, face_num) to the nested index in 64-bit
static int64_t xyf2nest64 (int64_t nside, int64_t ix, int64_t iy, int64_t face_num) {
    return (face_num * nside * nside) + spread_bits64(ix) + (spread_bits64(iy) << 1);
}

// Main 64-bit version of ang2pix_nest function
// sth = sin(theta); used near the poles, where 1-|z| loses precision
int64_t ang2pix_nest_z_phi64 (int64_t nside, double z, double sth, double phi) {
    double za = fabs(z);
    double tt = fmod(phi, twopi) * inv_halfpi; /* in [0,4) */
    int64_t face_num, ix, iy;

    if (za <= twothird) { /* Equatorial region */
        double temp1 = nside * (0.5 + tt);
        double temp2 = nside * (z * 0.75);
        int64_t jp = (int64_t)(temp1 - temp2); /* index of ascending edge line */
        int64_t jm = (int64_t)(temp1 + temp2); /* index of descending edge line */
        int64_t ifp = jp / nside;  /* in {0,4} */
        int64_t ifm = jm / nside;
        face_num = (ifp == ifm) ? (ifp | 4) : ((ifp < ifm) ? ifp : (ifm + 8));

        ix = jm & (nside - 1);
        iy = nside - (jp & (nside - 1)) - 1;
    } else { /* Polar region */
        int64_t ntt = (int64_t)tt, jp, jm;
        double tp, tmp;
        if (ntt >= 4) ntt = 3;
        tp = tt - ntt;
        tmp = (za < 0.99) ? nside * sqrt(3 * (1 - za))
                          : nside * sth / sqrt((1 + za) / 3);

        jp = (int64_t)(tp * tmp); /* increasing edge line index */
        jm = (int64_t)((1.0 - tp) * tmp); /* decreasing edge line index */
        if (jp >= nside) jp = nside - 1; /* for points too close to the boundary */
        if (jm >= nside) jm = nside - 1;
        if (z >= 0) {
            face_num = ntt;  /* in {0,3} */
            ix = nside - jm - 1;
            iy = nside - jp - 1;
        } else {
            face_num = ntt + 8; /* in {8,11} */
            ix = jp;
            iy = jm;
        }
    }

    return xyf2nest64(nside, ix, iy, face_num);
}

// Gateway function for the MEX interface with input (nside, long, lat arrays)
void mexFunction(int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[]) {
    if (nrhs != 3) {
        mexErrMsgIdAndTxt("ang2pix_nest_mex:nrhs", "Three inputs required: nside, long, lat");
    }
    if (nlhs != 1) {
        mexErrMsgIdAndTxt("ang2pix_nest_mex:nlhs", "One output required.");
    }

    // Nside: an integer in 1..2^29
    if (mxIsComplex(prhs[0]) || mxGetNumberOfElements(prhs[0]) != 1) {
        mexErrMsgIdAndTxt("ang2pix_nest_mex:nside", "Nside must be a real scalar.");
    }
    double nside_d = mxGetScalar(prhs[0]);
    if (!(nside_d >= 1) || nside_d > (double)MAX_NSIDE || nside_d != floor(nside_d)) {
        mexErrMsgIdAndTxt("ang2pix_nest_mex:nside", "Nside must be an integer between 1 and 2^29.");
    }
    int64_t nside = (int64_t)nside_d;
    if ((nside & (nside - 1)) != 0) {
        mexErrMsgIdAndTxt("ang2pix_nest_mex:nside", "Nside must be a power of 2 for the nested scheme.");
    }

    // Longitude and latitude must be real double arrays (read as double below)
    if (!mxIsDouble(prhs[1]) || !mxIsDouble(prhs[2]) || mxIsComplex(prhs[1]) || mxIsComplex(prhs[2])) {
        mexErrMsgIdAndTxt("ang2pix_nest_mex:inputType", "Longitude and latitude must be real double arrays.");
    }
    double *longitude = mxGetPr(prhs[1]);
    double *latitude = mxGetPr(prhs[2]);

    // Get the dimensions of the input arrays
    const mwSize *dims = mxGetDimensions(prhs[1]);
    size_t num_elements = mxGetNumberOfElements(prhs[1]);

    // Check that longitude and latitude have the same size
    if (num_elements != mxGetNumberOfElements(prhs[2])) {
        mexErrMsgIdAndTxt("ang2pix_nest_mex:inputSize", "Longitude and latitude arrays must be of the same size.");
    }

    // Prepare the output array with the same dimensions as the input
    plhs[0] = mxCreateNumericArray(mxGetNumberOfDimensions(prhs[1]), dims, mxINT64_CLASS, mxREAL);
    int64_t *output = (int64_t *)mxGetData(plhs[0]);

    // Parallelize the loop using OpenMP
    #pragma omp parallel for
    for (size_t i = 0; i < num_elements; i++) {
        // Convert lat and long to z and phi
        double theta = pi / 2.0 - latitude[i]; // Convert latitude to colatitude
        double z = cos(theta);
        double sth = sin(theta);
        double phi = longitude[i];

        // Calculate the nested index
        output[i] = ang2pix_nest_z_phi64(nside, z, sth, phi);
    }
}
