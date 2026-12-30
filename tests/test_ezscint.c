//! \file
//! Check the interpolation of winds between several types of grids, and from many grids to the same one

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <rmn.h>

#ifdef __GLIBC__
#include <malloc.h>
#endif

enum { NB_CALLS = 10 };

static const double DEG = 3.14159265358979323846 / 180.0;

typedef struct {
    const char * name;
    int id;
    //! Yin-Yang grids have 2 panels. For the other ones, the panel is the grid itself.
    int nb_panels, panel[2];
    //! Number of points of a panel
    int npts;
} grid;


//! Number of bytes currently allocated, if it is known
static long allocated_bytes(void) {
#if defined(__GLIBC__) && defined(__GLIBC_PREREQ)
#if __GLIBC_PREREQ(2, 33)
    const struct mallinfo2 info = mallinfo2();
    return info.uordblks + info.hblkhd;
#endif
#endif
    return 0;
}


static grid regular(const char * name, const char * grtyp, int ni, int nj, float xg1, float xg2, float xg3, float xg4) {
    int ig1, ig2, ig3, ig4;
    f77name(cxgaig)((char *)grtyp, &ig1, &ig2, &ig3, &ig4, &xg1, &xg2, &xg3, &xg4, 1);
    const int id = c_ezqkdef(ni, nj, (char *)grtyp, ig1, ig2, ig3, ig4, 0);
    return (grid){name, id, 1, {id}, ni * nj};
}


//! Z grid defined on a rotated E grid
static grid rotated(const char * name, int ni, int nj, float lon0, float lat0, float xg1, float xg2, float xg3, float xg4) {
    int ig1, ig2, ig3, ig4;
    f77name(cxgaig)("E", &ig1, &ig2, &ig3, &ig4, &xg1, &xg2, &xg3, &xg4, 1);
    float ax[ni], ay[nj];
    for (int i = 0; i < ni; i++) ax[i] = lon0 + (360.0f - 2.0f * lon0) * i / (ni - 1);
    for (int j = 0; j < nj; j++) ay[j] = lat0 * (1.0f - 2.0f * j / (nj - 1));
    const int id = c_ezgdef_fmem(ni, nj, "Z", "E", ig1, ig2, ig3, ig4, ax, ay);
    return (grid){name, id, 1, {id}, ni * nj};
}


static grid yinyang(const char * name, int ni, int nj) {
    const int yin = rotated("Yin", ni, nj, 40.0f, -50.0f, 0.0f, 180.0f, 0.0f, 270.0f).id;
    const int yan = rotated("Yang", ni, nj, 40.0f, -50.0f, 0.0f, 0.0f, 90.0f, 0.0f).id;
    int subgrids[2] = {yin, yan};
    return (grid){name, c_ezgdef_supergrid(ni, nj, "U", "F", 1, 2, subgrids), 2, {yin, yan}, ni * nj};
}


//! Exact wind (towards the east and the north): the same vector everywhere in space, thus smooth at the poles
static void exact_wind(double lat, double lon, double * east, double * north) {
    const double x = 40.0, y = -20.0, z = 30.0;
    *east = y * cos(lon * DEG) - x * sin(lon * DEG);
    *north = z * cos(lat * DEG) - (x * cos(lon * DEG) + y * sin(lon * DEG)) * sin(lat * DEG);
}


//! \return Number of errors
static int check_winds(const grid * in, const grid * out, const char * degree) {
    const int nb_in = in->nb_panels * in->npts, nb_out = out->nb_panels * out->npts;
    const int nb_max = in->npts > out->npts ? in->npts : out->npts;
    float * const uuin = malloc(2 * nb_in * sizeof(float)), * const vvin = &uuin[nb_in];
    float * const first = calloc(2 * nb_out, sizeof(float));
    float * const result = calloc(2 * nb_out, sizeof(float));
    float * const lat = malloc(4 * nb_max * sizeof(float));
    float * const lon = &lat[nb_max], * const speed = &lat[2 * nb_max], * const direction = &lat[3 * nb_max];

    for (int p = 0; p < in->nb_panels; p++) {
        c_gdll(in->panel[p], lat, lon);
        for (int i = 0; i < in->npts; i++) {
            double east, north;
            exact_wind(lat[i], lon[i], &east, &north);
            speed[i] = hypot(east, north);
            direction[i] = atan2(-east, -north) / DEG;
        }
        c_gduvfwd(in->panel[p], &uuin[p * in->npts], &vvin[p * in->npts], speed, direction, lat, lon, in->npts);
    }

    // The rotation of the winds is computed by the first call. The next ones must give the same result, and
    // must not lose memory: with a leak, the number of allocated bytes would increase every time.
    c_ezsetopt("interp_degree", (char *)degree);
    c_ezdefset(out->id, in->id);
    c_ezuvint(first, &first[nb_out], uuin, vvin);
    int nb_different = 0;
    long lost = 0;
    for (int call = 0; call < NB_CALLS; call++) {
        const long before = allocated_bytes();
        c_ezuvint(result, &result[nb_out], uuin, vvin);
        const long increase = allocated_bytes() - before;
        if (call == 0 || increase < lost) lost = increase;
        if (memcmp(first, result, 2 * nb_out * sizeof(float)) != 0) nb_different++;
    }

    double max_error = 0.0;
    for (int p = 0; p < out->nb_panels; p++) {
        c_gdll(out->panel[p], lat, lon);
        c_gdwdfuv(out->panel[p], speed, direction, &result[p * out->npts], &result[nb_out + p * out->npts], lat, lon, out->npts);
        for (int i = 0; i < out->npts; i++) {
            double east, north;
            exact_wind(lat[i], lon[i], &east, &north);
            const double error = hypot(-speed[i] * sin(direction[i] * DEG) - east, -speed[i] * cos(direction[i] * DEG) - north);
            if (!isnan(max_error) && !(error <= max_error)) max_error = error; // Keeps the first NaN
        }
    }
    free(uuin);
    free(first);
    free(result);
    free(lat);

    // The interpolation itself is less accurate around the poles of the input grid, where the components vary quickly
    const int ok = max_error < 0.3 && nb_different == 0 && lost <= 0;
    printf("%-6s %-8s -> %-8s largest error %.2g, different calls %d, bytes lost per call %ld%s\n",
           degree, in->name, out->name, max_error, nb_different, lost, ok ? "" : "  <-- ERROR");
    return !ok;
}


//! Interpolate a field whose exact values are known: lon + 2 lat
//! \return Number of errors
static int check_scalar(const grid * out, const grid * in) {
    float * const field = malloc(2 * in->npts * sizeof(float)), * const lat_in = &field[in->npts];
    float * const expected = malloc(3 * out->npts * sizeof(float));
    float * const lat_out = &expected[out->npts], * const result = &expected[2 * out->npts];
    c_gdll(in->id, lat_in, field);
    c_gdll(out->id, lat_out, expected);
    for (int i = 0; i < in->npts; i++) field[i] += 2.0f * lat_in[i];
    for (int i = 0; i < out->npts; i++) expected[i] += 2.0f * lat_out[i];
    c_ezsetopt("interp_degree", "linear");
    c_ezdefset(out->id, in->id);
    c_ezsint(result, field);
    int nb_different = 0;
    for (int i = 0; i < out->npts; i++) {
        if (!(fabsf(result[i] - expected[i]) < 0.01f)) nb_different++;
    }
    if (nb_different > 0) printf("Interpolation from grid %d to grid %d: %d wrong points  <-- ERROR\n", in->id, out->id, nb_different);
    free(field);
    free(expected);
    return nb_different > 0;
}


//! One of 100 different input grids
static grid input_grid(int index, float lat0) {
    return regular("Input", "L", 100 + index, 50, lat0, 80.0f - 0.25f * index, 1.0f, 1.0f);
}


//! Use many input grids with the same output grid, so that the table of its input grids must be enlarged
//! \return Number of errors
static int check_many_grids(void) {
    enum { NB_OTHERS = 200, NB_INPUTS = 100 };
    // The ids of the input grids must be larger than the size of the table
    for (int i = 0; i < NB_OTHERS; i++) regular("Other", "L", 10, 10, 0.0f, 0.5f * i, 0.5f, 0.5f);

    const grid out = regular("Output", "L", 20, 10, 0.0f, 100.0f, 1.0f, 1.0f);
    int nb_errors = 0;
    for (int round = 0; round < 2; round++) {
        for (int i = 0; i < NB_INPUTS; i++) {
            const grid in = input_grid(i, -20.0f);
            nb_errors += check_scalar(&out, &in);
        }
    }
    return nb_errors;
}


int main(void) {
    const grid grids[] = {
        // These ones cover the sphere, and are also used as input
        regular("L", "L", 361, 181, -90.0f, 0.0f, 1.0f, 1.0f),
        rotated("Z", 361, 180, 0.0f, -89.5f, 40.0f, 180.0f, 0.0f, 270.0f),
        yinyang("Yin-Yang", 281, 101),
        regular("E", "E", 181, 91, 40.0f, 180.0f, 0.0f, 270.0f),
        regular("N", "N", 101, 101, 51.0f, 51.0f, 50000.0f, 21.0f)
    };
    int nb_errors = 0;
    for (int in = 0; in < 3; in++) {
        for (int out = 0; out < 5; out++) {
            nb_errors += check_winds(&grids[in], &grids[out], "linear");
            nb_errors += check_winds(&grids[in], &grids[out], "cubic");
        }
    }
    nb_errors += check_many_grids();
    return nb_errors == 0 ? EXIT_SUCCESS : EXIT_FAILURE;
}
