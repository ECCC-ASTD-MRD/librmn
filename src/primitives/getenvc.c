// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 1992-2026 ECCC

#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include <App.h>
#include <rmn/rpnmacros.h>


//! Get environement variable value
void f77name(getenvc2) (
    //! [in] Name of the environment variable to get
    const char * const name,
    //! [out] Value of the environement variable if found.  Blank otherwise.
    char *value,
    //! [in] If non-zero, don't print message when variable not found
    const int quiet,
    //! [in] Name length
    F2Cl nameLen,
    //! [in] Value length
    F2Cl valueLen
) {
    int tempLen = nameLen + 1;

    // Transfert de name dans une chaine
    char *temp = (char *) malloc( tempLen ) ;

    int realNameLen;
    for ( realNameLen = 0 ; realNameLen < nameLen && name[realNameLen] != ' ' ; realNameLen++ ) {
        temp[realNameLen] = name[realNameLen];
    }
    temp[realNameLen] = '\0';
    //Lib_Log(APP_LIBRMN,APP_DEBUG,"%s:  EnvVarName=\"%s\"\n",__func__,temp);

    char *envVal = getenv( temp );

    for ( int i = 0 ; i < valueLen ; i++ ) {
        value[i] = ' ';
    }

    if (envVal != NULL) {
        if ( tempLen != 1 ) {
            //! \todo Throw a warning when the value length is to small for the environement variable's value

            int envValLen = strlen(envVal);
            for ( int i = 0; i < envValLen && i < valueLen; i++ ) {
                value[i] = envVal[i];
            }
        }
    } else {
        Lib_Log(APP_LIBRMN,APP_DEBUG,"%s: %s Not found in environment\n",__func__,temp);
    }
    free( temp );
}


//! Get environement variable value
//! Wrapper to getenvc2 to mimic old behaviour
void f77name(getenvc) (
    //! [in] Name of the environment variable to get
    const char * const name,
    //! [out] Value of the environement variable if found.  Blank otherwise.
    char * const value,
    //! [in] Name length
    F2Cl nameLen,
    //! [in] Value length
    F2Cl valueLen
) {
    f77name(getenvc2)(name, value, 1, nameLen, valueLen);
}
