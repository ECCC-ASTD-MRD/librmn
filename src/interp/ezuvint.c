/* RMNLIB - Library of useful routines for C and FORTRAN programming
 * Copyright (C) 1975-2001  Division de Recherche en Prevision Numerique
 *                          Environnement Canada
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public
 * License as published by the Free Software Foundation,
 * version 2.1 of the License.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public
 * License along with this library; if not, write to the
 * Free Software Foundation, Inc., 59 Temple Place - Suite 330,
 * Boston, MA 02111-1307, USA.
 */

#include <stdlib.h>

#include <rmn/ezscint.h>
#include "ez_funcdef.h"


//! Rotate winds from the axes of the input grid to the axes of the output grid
void ez_rotate_winds(
    //! [in] Input grid
    int32_t gdin,
    //! [in] Output grid
    int32_t gdout,
    //! [in,out] X component of the winds
    float *uu,
    //! [in,out] Y component of the winds
    float *vv,
    //! [in] Latitudes of the points
    float *lat,
    //! [in] Longitudes of the points
    float *lon,
    //! [in] Number of points
    int32_t npts,
    //! [in,out] Cosine of the rotation for each point, then its sine. Computed on the first call (NULL), then reused.
    float **rotation
) {
    if (*rotation == NULL) {
        float * const cosa = (float *) malloc(2 * sizeof(float) * npts);
        float * const sina = &cosa[npts];
        float * const spd = (float *) malloc(npts * sizeof(float));
        float * const dir = (float *) malloc(npts * sizeof(float));
        // The wind (1, 0) on the input grid is (cos, sin) on the output grid
        for (int32_t i = 0; i < npts; i++) {
            cosa[i] = 1.0f;
            sina[i] = 0.0f;
        }
        c_gdwdfuv(gdin, spd, dir, cosa, sina, lat, lon, npts);
        c_gduvfwd(gdout, cosa, sina, spd, dir, lat, lon, npts);
        free(spd);
        free(dir);
        *rotation = cosa;
    }

    const float * const cosa = *rotation;
    const float * const sina = &cosa[npts];
    for (int32_t i = 0; i < npts; i++) {
        const float uu_in = uu[i];
        uu[i] = cosa[i] * uu_in - sina[i] * vv[i];
        vv[i] = sina[i] * uu_in + cosa[i] * vv[i];
    }
}


int32_t f77name(ezuvint)(float *uuout, float *vvout, float *uuin, float *vvin)
{
    return c_ezuvint(uuout, vvout, uuin, vvin);
}

int32_t c_ezuvint(float *uuout, float *vvout, float *uuin, float *vvin)
{
    int32_t gdin = iset_gdin;
    int32_t gdrow_in, gdcol_in;
    c_gdkey2rowcol(gdin, &gdrow_in, &gdcol_in);

    int32_t gdout= iset_gdout;
    int32_t gdrow_out, gdcol_out;
    c_gdkey2rowcol(gdout, &gdrow_out,&gdcol_out);

    if (Grille[gdrow_in][gdcol_in].nsubgrids > 0 || Grille[gdrow_out][gdcol_out].nsubgrids > 0) {
        int32_t icode = c_ezyyuvint(uuout, vvout, uuin, vvin, gdout, gdin);
        iset_gdin = gdin;
        iset_gdout = gdout;
        return icode;
    }
    return c_ezuvint_orig(uuout, vvout, uuin,vvin);
}

int32_t c_ezuvint_orig(float *uuout, float *vvout, float *uuin, float *vvin)
{

    int32_t gdin = iset_gdin;
    int32_t gdrow_in, gdcol_in;
    c_gdkey2rowcol(gdin,  &gdrow_in,  &gdcol_in);

    int32_t gdout = iset_gdout;
    int32_t gdrow_out, gdcol_out;
    c_gdkey2rowcol(gdout, &gdrow_out, &gdcol_out);

    int32_t npts = Grille[gdrow_out][gdcol_out].ni*Grille[gdrow_out][gdcol_out].nj;
    ez_calclatlon(gdout);

    groptions.vecteur = VECTEUR;

    int32_t ierc = 0;
    groptions.symmetrie = SYM;
    int32_t ierc1 = c_ezsint(uuout,uuin);
    groptions.symmetrie = ANTISYM;
    int32_t ierc2 = c_ezsint(vvout,vvin);
    groptions.symmetrie = SYM;
    if (ierc1 == 2 || ierc2 == 2) {
        ierc = 2;
    }

    if (groptions.polar_correction == 1) {
        ez_corrvec(uuout, vvout, uuin, vvin, gdin, gdout);
    }

    int32_t idx_gdin = c_find_gdin(gdin, gdout);
    ez_rotate_winds(gdin, gdout, uuout, vvout,
                Grille[gdrow_out][gdcol_out].lat, Grille[gdrow_out][gdcol_out].lon, npts,
                &Grille[gdrow_out][gdcol_out].gset[idx_gdin].rot);

    groptions.vecteur = SCALAIRE;

    return ierc;
}

