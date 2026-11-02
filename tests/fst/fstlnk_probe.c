#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <App.h>
#include <rmn.h>

//! Probe for the link/search boundary behaviour of the fst98 interface, on BOTH the XDF and
//! the RSF backends:
//!  - create three files, each with a single record (distinguished by ip1). Files 1 and 2
//!    share a backend; file 3 uses the OPPOSITE backend, so the chain mixes backends.
//!  - open all three, link them (file 1 is the head, file 2 after it, file 3 after that)
//!  - find the first record in the chain (should be file 1's, ip1=1)
//!  - continue the search from that record (should land on file 2's record, ip1=2)
//!  - continue the search from THAT record (should land on file 3's record, ip1=3)
//!
//! The third step is the interesting one: it starts a new search from a handle that lives in
//! the MIDDLE of the chain (file 2), and file 3 is a different backend than files 1 and 2.
//! The c_fstinfx and c_fstlirx dispatchers must locate the file that owns the starting handle
//! and begin the chain walk there, otherwise the search never reaches file 3. (The fst24
//! interface is not exercised here: its query object tracks its own position and that
//! behaviour is already covered by the other FST tests.)
//!
//! For each backend the test reports whether the search crossed into file 2 AND file 3. It
//! exits non-zero if any backend fails, so it doubles as a regression check once the boundary
//! behaviour is known to be correct.

//! Create a single-record file of the given backend with the given ip1.
int create_file(const int is_rsf, const char* filename, const int ip1) {
    remove(filename);

    int iun = 0;
    c_fnom(&iun, filename, "RND+R/W", 0);
    const char* ouv_options = is_rsf ? "RND+RSF" : "RND+XDF";
    if (c_fstouv(iun, ouv_options) < 0) {
        App_Log(APP_ERROR, "c_fstouv (create) failed for %s\n", filename);
        return -1;
    }

    float field[1] = {1.0f};
    const int ier = c_fstecr(field, NULL, -32, iun, 20250101, 0, 0, 1, 1, 1,
                             ip1, 0, 0, "P", "PRB", "PROBE", "X", 0, 0, 0, 0,
                             FST_TYPE_REAL_IEEE, FST_NO);
    if (ier < 0) {
        App_Log(APP_ERROR, "c_fstecr failed for %s (ier=%d)\n", filename, ier);
        return -1;
    }

    c_fstfrm(iun);
    c_fclos(iun);
    return 0;
}

//! Read back the ip1 of the record at the given handle.
int get_ip1(const int handle, int* ip1) {
    int dateo, deet, npas, ni, nj, nk, nbits, datyp, ip2, ip3;
    int ig1, ig2, ig3, ig4, swa, lng, dltf, ubc, extra1, extra2, extra3;
    char typvar[FST_TYPVAR_LEN + 1] = {0};
    char nomvar[FST_NOMVAR_LEN + 1] = {0};
    char etiket[FST_ETIKET_LEN + 1] = {0};
    char grtyp[FST_GTYP_LEN + 1] = {0};

    const int ier = c_fstprm(handle, &dateo, &deet, &npas, &ni, &nj, &nk, &nbits, &datyp,
                             ip1, &ip2, &ip3, typvar, nomvar, etiket, grtyp,
                             &ig1, &ig2, &ig3, &ig4, &swa, &lng, &dltf, &ubc,
                             &extra1, &extra2, &extra3);
    if (ier < 0) {
        App_Log(APP_ERROR, "c_fstprm failed (ier=%d)\n", ier);
        return -1;
    }
    return 0;
}

//! fst98 interface: open, link, fstinf (first record), fstinfx (continue), fstinfx (continue again).
//! Returns 0 if the search crossed into file 2 (ip1=2) AND file 3 (ip1=3), non-zero otherwise.
int test_fst98(const char* name, const char* filename_1, const char* filename_2, const char* filename_3) {
    int iun1 = 0;
    c_fnom(&iun1, filename_1, "RND+R/O", 0);
    if (c_fstouv(iun1, "RND+R/O") < 0) {
        App_Log(APP_ERROR, "[%s/fst98] c_fstouv (read) failed for %s\n", name, filename_1);
        return -1;
    }
    int iun2 = 0;
    c_fnom(&iun2, filename_2, "RND+R/O", 0);
    if (c_fstouv(iun2, "RND+R/O") < 0) {
        App_Log(APP_ERROR, "[%s/fst98] c_fstouv (read) failed for %s\n", name, filename_2);
        c_fclos(iun1);
        return -1;
    }
    int iun3 = 0;
    c_fnom(&iun3, filename_3, "RND+R/O", 0);
    if (c_fstouv(iun3, "RND+R/O") < 0) {
        App_Log(APP_ERROR, "[%s/fst98] c_fstouv (read) failed for %s\n", name, filename_3);
        c_fclos(iun1);
        c_fclos(iun2);
        return -1;
    }

    // Link them: file 1 is the head, file 2 is chained after it, file 3 after that
    int32_t units[3] = {iun1, iun2, iun3};
    if (c_fstlnk(units, 3) != 0) {
        App_Log(APP_ERROR, "[%s/fst98] c_fstlnk failed\n", name);
        c_fclos(iun1);
        c_fclos(iun2);
        c_fclos(iun3);
        return -1;
    }

    int ni, nj, nk;
    const int handle1 = c_fstinf(iun1, &ni, &nj, &nk, -1, "", -1, -1, -1, "", "");
    int ip1_1 = -1;
    if (handle1 >= 0) get_ip1(handle1, &ip1_1);
    App_Log(APP_INFO, "[%s/fst98] fstinf: handle=%d ip1=%d (expected 1)\n", name, handle1, ip1_1);

    // Continue the search from handle1; should land on file 2's record (ip1=2)
    const int handle2 = c_fstinfx(handle1, iun1, &ni, &nj, &nk, -1, "", -1, -1, -1, "", "");
    int ip1_2 = -1;
    if (handle2 >= 0) get_ip1(handle2, &ip1_2);
    App_Log(APP_INFO, "[%s/fst98] fstinfx #1: handle=%d ip1=%d (expected 2)\n", name, handle2, ip1_2);

    // Continue the search from handle2 (which lives in file 2); should land on file 3's record (ip1=3).
    // NOTE: this exposes a flaw in the c_fstinfx dispatcher — it always starts the search at the
    // file given by iun (file 1 here) and passes the caller's handle straight to that file's search.
    // Since handle2 belongs to file 2, file 1's search rejects it (ERR_BAD_HNDL) and the search never
    // reaches file 3.
    const int handle3 = c_fstinfx(handle2, iun1, &ni, &nj, &nk, -1, "", -1, -1, -1, "", "");
    int ip1_3 = -1;
    if (handle3 >= 0) get_ip1(handle3, &ip1_3);
    App_Log(APP_INFO, "[%s/fst98] fstinfx #2: handle=%d ip1=%d (expected 3)\n", name, handle3, ip1_3);

    c_fstunl();
    c_fstfrm(iun1);
    c_fstfrm(iun2);
    c_fstfrm(iun3);
    c_fclos(iun1);
    c_fclos(iun2);
    c_fclos(iun3);

    if (handle1 < 0 || ip1_1 != 1) {
        App_Log(APP_ERROR, "[%s/fst98] fstinf did not find file 1's record\n", name);
        return -1;
    }
    if (handle2 < 0 || ip1_2 != 2) {
        App_Log(APP_ERROR, "[%s/fst98] fstinfx #1 did NOT cross into file 2 (bug)\n", name);
        return -1;
    }
    if (handle3 < 0 || ip1_3 != 3) {
        App_Log(APP_ERROR, "[%s/fst98] fstinfx #2 did NOT cross into file 3 (mid-chain handle flaw)\n", name);
        return -1;
    }
    return 0;
}

//! fst98 interface: open, link, fstlir (first record), fstlirx (continue), fstlirx (continue again).
//! Same pattern as test_fst98 but exercises the c_fstlirx dispatcher, which has the same
//! mid-chain-handle flaw as c_fstinfx. Returns 0 if the search crossed into file 2 (ip1=2)
//! AND file 3 (ip1=3), non-zero otherwise.
int test_fstlirx(const char* name, const char* filename_1, const char* filename_2, const char* filename_3) {
    int iun1 = 0;
    c_fnom(&iun1, filename_1, "RND+R/O", 0);
    if (c_fstouv(iun1, "RND+R/O") < 0) {
        App_Log(APP_ERROR, "[%s/fstlirx] c_fstouv (read) failed for %s\n", name, filename_1);
        return -1;
    }
    int iun2 = 0;
    c_fnom(&iun2, filename_2, "RND+R/O", 0);
    if (c_fstouv(iun2, "RND+R/O") < 0) {
        App_Log(APP_ERROR, "[%s/fstlirx] c_fstouv (read) failed for %s\n", name, filename_2);
        c_fclos(iun1);
        return -1;
    }
    int iun3 = 0;
    c_fnom(&iun3, filename_3, "RND+R/O", 0);
    if (c_fstouv(iun3, "RND+R/O") < 0) {
        App_Log(APP_ERROR, "[%s/fstlirx] c_fstouv (read) failed for %s\n", name, filename_3);
        c_fclos(iun1);
        c_fclos(iun2);
        return -1;
    }

    // Link them: file 1 is the head, file 2 is chained after it, file 3 after that
    int32_t units[3] = {iun1, iun2, iun3};
    if (c_fstlnk(units, 3) != 0) {
        App_Log(APP_ERROR, "[%s/fstlirx] c_fstlnk failed\n", name);
        c_fclos(iun1);
        c_fclos(iun2);
        c_fclos(iun3);
        return -1;
    }

    float field[1] = {0.0f};
    int ni, nj, nk;

    // Read the first record in the chain (should be file 1's, ip1=1)
    const int handle1 = c_fstlir(field, iun1, &ni, &nj, &nk, -1, "", -1, -1, -1, "", "");
    int ip1_1 = -1;
    if (handle1 >= 0) get_ip1(handle1, &ip1_1);
    App_Log(APP_INFO, "[%s/fstlirx] fstlir: handle=%d ip1=%d (expected 1)\n", name, handle1, ip1_1);

    // Continue the read from handle1; should land on file 2's record (ip1=2)
    const int handle2 = c_fstlirx(field, handle1, iun1, &ni, &nj, &nk, -1, "", -1, -1, -1, "", "");
    int ip1_2 = -1;
    if (handle2 >= 0) get_ip1(handle2, &ip1_2);
    App_Log(APP_INFO, "[%s/fstlirx] fstlirx #1: handle=%d ip1=%d (expected 2)\n", name, handle2, ip1_2);

    // Continue the read from handle2 (which lives in file 2); should land on file 3's record (ip1=3).
    // NOTE: this exposes the same flaw in the c_fstlirx dispatcher as in c_fstinfx — it always
    // starts the search at the file given by iun (file 1 here) and passes the caller's handle
    // straight to that file's search, so a mid-chain handle is rejected and file 3 is never reached.
    const int handle3 = c_fstlirx(field, handle2, iun1, &ni, &nj, &nk, -1, "", -1, -1, -1, "", "");
    int ip1_3 = -1;
    if (handle3 >= 0) get_ip1(handle3, &ip1_3);
    App_Log(APP_INFO, "[%s/fstlirx] fstlirx #2: handle=%d ip1=%d (expected 3)\n", name, handle3, ip1_3);

    c_fstunl();
    c_fstfrm(iun1);
    c_fstfrm(iun2);
    c_fstfrm(iun3);
    c_fclos(iun1);
    c_fclos(iun2);
    c_fclos(iun3);

    if (handle1 < 0 || ip1_1 != 1) {
        App_Log(APP_ERROR, "[%s/fstlirx] fstlir did not find file 1's record\n", name);
        return -1;
    }
    if (handle2 < 0 || ip1_2 != 2) {
        App_Log(APP_ERROR, "[%s/fstlirx] fstlirx #1 did NOT cross into file 2 (bug)\n", name);
        return -1;
    }
    if (handle3 < 0 || ip1_3 != 3) {
        App_Log(APP_ERROR, "[%s/fstlirx] fstlirx #2 did NOT cross into file 3 (mid-chain handle flaw)\n", name);
        return -1;
    }
    return 0;
}

//! Run the fst98 interface against a freshly created trio of files. Files 1 and 2 use the
//! given backend; file 3 uses the opposite backend, so the linked chain mixes backends.
//! Returns 0 only if the search crossed into file 2 AND file 3.
int test_backend(const int is_rsf) {
    const char* name = is_rsf ? "RSF" : "XDF";
    const int is_rsf_3 = !is_rsf;  // file 3 uses the opposite backend
    char filename_1[64], filename_2[64], filename_3[64];
    snprintf(filename_1, sizeof(filename_1), "fstlnk_probe_1.%s", is_rsf ? "rsf" : "xdf");
    snprintf(filename_2, sizeof(filename_2), "fstlnk_probe_2.%s", is_rsf ? "rsf" : "xdf");
    snprintf(filename_3, sizeof(filename_3), "fstlnk_probe_3.%s", is_rsf_3 ? "rsf" : "xdf");

    // Create three single-record files (distinguished by ip1); file 3 is the opposite backend
    if (create_file(is_rsf, filename_1, 1) != 0) return -1;
    if (create_file(is_rsf, filename_2, 2) != 0) return -1;
    if (create_file(is_rsf_3, filename_3, 3) != 0) return -1;

    const int r98 = test_fst98(name, filename_1, filename_2, filename_3);
    const int rlirx = test_fstlirx(name, filename_1, filename_2, filename_3);

    App_Log(APP_INFO, "[%s] fst98 (fstinf/fstinfx):  %s\n", name, r98 == 0 ? "crossed into file 2 AND 3" : "FAILED to cross (bug)");
    App_Log(APP_INFO, "[%s] fst98 (fstlir/fstlirx):  %s\n", name, rlirx == 0 ? "crossed into file 2 AND 3" : "FAILED to cross (bug)");

    // Keep the files for inspection
    // remove(filename_1);
    // remove(filename_2);
    // remove(filename_3);

    return (r98 == 0 && rlirx == 0) ? 0 : -1;
}

int main(void) {
    int failures = 0;
    if (test_backend(0) != 0) failures++;  // XDF
    if (test_backend(1) != 0) failures++;  // RSF

    App_Log(APP_INFO, "=== SUMMARY: %d backend(s) with a search failure ===\n", failures);
    return failures == 0 ? 0 : 1;
}
