#include <stdint.h>
#include <math.h>
#include <stdio.h>
#include <omp.h>  // Include OpenMP header
#include "mex.h"

#define pi 3.141592653589793238462643383279502884197
#define twopi (2.0 * pi)
#define halfpi (pi / 2.0)
#define MAX_NSIDE ((int64_t)1 << 29)

// Utility functions from the HEALPix library
int64_t isqrt64(int64_t v) {
    int64_t res = sqrt(v + 0.5);
    if (v < ((int64_t)(1) << 50)) return (long)res;
    if (res * res > v)
        --res;
    else if ((res + 1) * (res + 1) <= v)
        ++res;
    return (long)res;
}

// Function to convert pixel index to (z, phi) in ring ordering.
// Near the poles (|z| > 0.99) z alone is not precise enough at high Nside,
// so sin(theta) is also returned in *sth and *have_sth is set to 1
// (same approach as in the HEALPix C library).
static void pix2ang_ring_z_phi64(int64_t nside_, int64_t pix, double *z, double *phi,
                                 double *sth, int *have_sth) {
    int64_t ncap_ = nside_ * (nside_ - 1) * 2;
    int64_t npix_ = 12 * nside_ * nside_;
    double fact2_ = 4.0 / npix_;

    *have_sth = 0;

    if (pix < ncap_) {  // North Polar cap
        int64_t iring = (1 + isqrt64(1 + 2 * pix)) >> 1;  // counted from North pole
        int64_t iphi = (pix + 1) - 2 * iring * (iring - 1);
        double tmp = (iring * iring) * fact2_;

        *z = 1.0 - tmp;
        if (*z > 0.99) {
            *sth = sqrt(tmp * (2.0 - tmp));
            *have_sth = 1;
        }
        *phi = (iphi - 0.5) * halfpi / iring;
    } else if (pix < (npix_ - ncap_)) {  // Equatorial region
        double fact1_ = (nside_ << 1) * fact2_;
        int64_t ip = pix - ncap_;
        int64_t iring = ip / (4 * nside_) + nside_;  // counted from North pole
        int64_t iphi = ip % (4 * nside_) + 1;

        // 1 if iring+nside is odd, 1/2 otherwise
        double fodd = ((iring + nside_) & 1) ? 1.0 : 0.5;
        int64_t nl2 = 2 * nside_;
        *z = (nl2 - iring) * fact1_;
        *phi = (iphi - fodd) * pi / nl2;
    } else {  // South Polar cap
        int64_t ip = npix_ - pix;
        int64_t iring = (1 + isqrt64(2 * ip - 1)) >> 1;  // counted from South pole
        int64_t iphi = 4 * iring + 1 - (ip - 2 * iring * (iring - 1));
        double tmp = (iring * iring) * fact2_;

        *z = -1.0 + tmp;
        if (*z < -0.99) {
            *sth = sqrt(tmp * (2.0 - tmp));
            *have_sth = 1;
        }
        *phi = (iphi - 0.5) * halfpi / iring;
    }
}

// Read element i of the pixel array as int64.
// Returns false if it is not a valid pixel index: negative, >= npix,
// or (for double input) NaN or not a whole number.
static inline bool read_pixel(const void *data, mxClassID pix_class, size_t i,
                              int64_t npix, int64_t *pix) {
    switch (pix_class) {
        case mxDOUBLE_CLASS: {
            double v = ((const double *)data)[i];
            if (!(v >= 0.0 && v < (double)npix && v == floor(v))) return false;
            *pix = (int64_t)v;
            return true;
        }
        case mxINT64_CLASS: {
            int64_t v = ((const int64_t *)data)[i];
            if (v < 0 || v >= npix) return false;
            *pix = v;
            return true;
        }
        case mxUINT64_CLASS: {
            uint64_t v = ((const uint64_t *)data)[i];
            if (v >= (uint64_t)npix) return false;
            *pix = (int64_t)v;
            return true;
        }
        default:
            return false;
    }
}

// Main MEX function
// Usage: [Lon, Lat] = pix2ang_ring(Nside, Pix)
//   Nside - integer, 1 to 2^29.
//   Pix   - pixel indices (double, int64 or uint64). Invalid indices give NaN.
//   Lon, Lat - column vectors [rad].
void mexFunction(int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[]) {
    if (nrhs != 2) {
        mexErrMsgIdAndTxt("pix2ang_ring_mex:nrhs", "Two inputs required: nside and pixel indices");
    }
    if (nlhs != 2) {
        mexErrMsgIdAndTxt("pix2ang_ring_mex:nlhs", "Two outputs required: longitude and latitude arrays");
    }

    // Nside: an integer between 1 and 2^29
    if (!mxIsNumeric(prhs[0]) || mxIsComplex(prhs[0]) || mxGetNumberOfElements(prhs[0]) != 1) {
        mexErrMsgIdAndTxt("pix2ang_ring_mex:nside", "Nside must be a real numeric scalar");
    }
    double nside_d = mxGetScalar(prhs[0]);
    if (!(nside_d >= 1.0 && nside_d <= (double)MAX_NSIDE && nside_d == floor(nside_d))) {
        mexErrMsgIdAndTxt("pix2ang_ring_mex:nside", "Nside must be an integer between 1 and 2^29");
    }
    int64_t nside = (int64_t)nside_d;
    int64_t npix = 12 * nside * nside;

    // Pixel indices: double, int64 or uint64
    mxClassID pix_class = mxGetClassID(prhs[1]);
    if (!(pix_class == mxDOUBLE_CLASS || pix_class == mxINT64_CLASS || pix_class == mxUINT64_CLASS) ||
        mxIsComplex(prhs[1]) || mxIsSparse(prhs[1])) {
        mexErrMsgIdAndTxt("pix2ang_ring_mex:pix", "Pixel indices must be real, full, double, int64 or uint64");
    }
    const void *pixel_data = mxGetData(prhs[1]);

    // Get the number of elements in the input pixel array
    size_t num_elements = mxGetNumberOfElements(prhs[1]);

    // Prepare the output arrays (column vectors)
    plhs[0] = mxCreateDoubleMatrix(num_elements, 1, mxREAL); // Longitudes
    plhs[1] = mxCreateDoubleMatrix(num_elements, 1, mxREAL); // Latitudes
    double *longitudes = mxGetPr(plhs[0]);
    double *latitudes = mxGetPr(plhs[1]);
    const double nan_value = mxGetNaN();

    // Parallelize the loop using OpenMP
    #pragma omp parallel for
    for (size_t i = 0; i < num_elements; i++) {
        int64_t ipix;
        if (!read_pixel(pixel_data, pix_class, i, npix, &ipix)) {
            // Not a valid pixel index for this Nside
            longitudes[i] = nan_value;
            latitudes[i]  = nan_value;
        } else {
            // Calculate z and phi from the pixel index in ring ordering
            double z, phi, sth = 0.0;
            int have_sth;
            pix2ang_ring_z_phi64(nside, ipix, &z, &phi, &sth, &have_sth);

            // Convert z to theta
            double theta = have_sth ? atan2(sth, z) : acos(z);

            // Convert theta to latitude and phi to longitude
            latitudes[i] = halfpi - theta; // Latitude
            longitudes[i] = phi; // Longitude
        }
    }
}
