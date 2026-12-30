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
#include <string.h>
#include <rmn/ezscint.h>
#include "ez_funcdef.h"


int32_t c_ezfreegridset(int32_t gdid, int32_t index)
{
    int32_t gdrow, gdcol;

    c_gdkey2rowcol(gdid,  &gdrow,  &gdcol);

    if (Grille[gdrow][gdcol].gset[index].x != NULL) {
        free(Grille[gdrow][gdcol].gset[index].x);
        Grille[gdrow][gdcol].gset[index].x  = NULL;
    }

    if (Grille[gdrow][gdcol].gset[index].y) {
        free(Grille[gdrow][gdcol].gset[index].y);
        Grille[gdrow][gdcol].gset[index].y  = NULL;
    }

    free(Grille[gdrow][gdcol].gset[index].rot);
    Grille[gdrow][gdcol].gset[index].rot = NULL;
    free(Grille[gdrow][gdcol].gset[index].yin2yin_rot);
    Grille[gdrow][gdcol].gset[index].yin2yin_rot = NULL;
    free(Grille[gdrow][gdcol].gset[index].yan2yin_rot);
    Grille[gdrow][gdcol].gset[index].yan2yin_rot = NULL;
    free(Grille[gdrow][gdcol].gset[index].yin2yan_rot);
    Grille[gdrow][gdcol].gset[index].yin2yan_rot = NULL;
    free(Grille[gdrow][gdcol].gset[index].yan2yan_rot);
    Grille[gdrow][gdcol].gset[index].yan2yan_rot = NULL;

    if (Grille[gdrow][gdcol].gset[index].gemin.lat_rot) {
        free(Grille[gdrow][gdcol].gset[index].gemin.lat_rot);
        free(Grille[gdrow][gdcol].gset[index].gemin.lon_rot);
        free(Grille[gdrow][gdcol].gset[index].gemin.sinlat_rot);
        free(Grille[gdrow][gdcol].gset[index].gemin.coslat_rot);
        free(Grille[gdrow][gdcol].gset[index].gemin.sinlon_rot);
        free(Grille[gdrow][gdcol].gset[index].gemin.coslon_rot);
        free(Grille[gdrow][gdcol].gset[index].gemin.sinlat_true);
        free(Grille[gdrow][gdcol].gset[index].gemin.coslat_true);
        free(Grille[gdrow][gdcol].gset[index].gemin.sinlon_true);
        free(Grille[gdrow][gdcol].gset[index].gemin.coslon_true);
        memset(&Grille[gdrow][gdcol].gset[index].gemin, (int) 0, sizeof(_gemgrid));
    }

    if (Grille[gdrow][gdcol].gset[index].gemout.lat_rot) {
        free(Grille[gdrow][gdcol].gset[index].gemout.lat_rot);
        free(Grille[gdrow][gdcol].gset[index].gemout.lon_rot);
        free(Grille[gdrow][gdcol].gset[index].gemout.sinlat_rot);
        free(Grille[gdrow][gdcol].gset[index].gemout.coslat_rot);
        free(Grille[gdrow][gdcol].gset[index].gemout.sinlon_rot);
        free(Grille[gdrow][gdcol].gset[index].gemout.coslon_rot);
        free(Grille[gdrow][gdcol].gset[index].gemout.sinlat_true);
        free(Grille[gdrow][gdcol].gset[index].gemout.coslat_true);
        free(Grille[gdrow][gdcol].gset[index].gemout.sinlon_true);
        free(Grille[gdrow][gdcol].gset[index].gemout.coslon_true);
        memset(&Grille[gdrow][gdcol].gset[index].gemout, (int) 0, sizeof(_gemgrid));
    }

    for (int32_t i = 0; i < NZONES; i++) {
        if (Grille[gdrow][gdcol].gset[index].zones[i].npts > 0) {
            free(Grille[gdrow][gdcol].gset[index].zones[i].x);
            free(Grille[gdrow][gdcol].gset[index].zones[i].y);
            free(Grille[gdrow][gdcol].gset[index].zones[i].idx);
            Grille[gdrow][gdcol].gset[index].zones[i].x = NULL;
            Grille[gdrow][gdcol].gset[index].zones[i].y = NULL;
            Grille[gdrow][gdcol].gset[index].zones[i].idx = NULL;
        }
    }
    return 0;
}
