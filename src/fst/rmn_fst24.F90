! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 2023-2026 ECCC

module rmn_fst24
    use App
    use f_c_strings_mod
    use rmn_fst_common
    use rmn_libc,           only: libc_free
    use rmn_meta
    use rmn_fst24_record
    use rmn_fst98,          only: c_fstrwd, c_fstweo, c_fsteof
    implicit none

    include 'fst24_interface.inc'

    integer, parameter, public :: MAX_PATH_LEN = 4096

    type :: fst_file
        private
        type(C_PTR) :: file_ptr = c_null_ptr ! Pointer to C file control structure
        logical :: is_link_only = .false.
    contains
        procedure, nopass :: is_valid => fst24_file_is_valid    !< \copydoc fst24_file_is_valid
        procedure, pass   :: is_open  => fst24_file_is_open     !< \copydoc fst24_file_is_open
        procedure, pass   :: get_name => fst24_file_get_name    !< \copydoc fst24_file_get_name
        procedure, pass   :: open     => fst24_file_open        !< \copydoc fst24_file_open
        procedure, pass   :: close    => fst24_file_close       !< \copydoc fst24_file_close
        procedure, pass   :: close_unlink => fst24_file_close_unlink       !< \copydoc fst24_file_close_unlink
        procedure, pass   :: get_num_records => fst24_file_get_num_records !< fst24_file_get_num_records
        procedure, pass   :: get_unit => fst24_file_get_unit    !< \copydoc fst24_file_get_unit
        procedure, pass   :: is_rsf   => fst24_file_is_rsf      !< \copydoc fst24_file_is_rsf
        procedure, pass   :: backend_name => fst24_file_backend_name !< \copydoc fst24_file_backend_name
        procedure, pass   :: get_c_ptr => fst24_file_get_c_ptr  !< \private \copydoc fst24_file_get_c_ptr
        procedure, pass   :: open_and_link => fst24_file_open_and_link  !< \copydoc fst24_file_open_and_link

        procedure, pass :: new_query => fst24_file_new_query !< \copydoc fst24_file_new_query
        procedure, pass :: read => fst24_file_read !< \copydoc fst24_file_read
        procedure, pass :: find_one => fst24_file_find_one !< \copydoc fst24_file_find_one
        procedure, pass :: get_record_by_index => fst24_file_get_record_by_index !< \copydoc fst24_file_get_record_by_index

        procedure, pass :: write => fst24_file_write    !< \copydoc fst24_file_write

        procedure, pass :: flush => fst24_file_flush !< \copydoc fst24_file_flush
        procedure, pass :: print_summary => fst24_file_print_summary !< \copydoc fst24_file_print_summary
        procedure, pass :: unlink => fst24_file_unlink  !< \copydoc fst24_file_unlink

        ! Sequential files
        procedure, pass :: eof    => fst24_file_eof !< \copydoc fst24_file_eof
        procedure, pass :: weo    => fst24_file_weo !< \copydoc fst24_file_weo
        procedure, pass :: rewind => fst24_file_rwd !< \copydoc fst24_file_rwd
    end type fst_file

    type :: fst_query
        private
        type(C_PTR) :: query_ptr = c_null_ptr ! Pointer to C fst_query structure
    contains
        procedure, pass :: is_valid   => fst_query_is_valid     !< \copydoc fst_query_is_valid
        procedure, pass :: find_next  => fst_query_find_next    !< \copydoc fst_query_find_next
        procedure, pass :: find_all   => fst_query_find_all     !< \copydoc fst_query_find_all
        procedure, pass :: find_count => fst_query_find_count   !< \copydoc fst_query_find_count
        procedure, pass :: read_next  => fst_query_read_next    !< \copydoc fst_query_read_next
        procedure, pass :: rewind     => fst_query_rewind       !< \copydoc fst_query_rewind
        procedure, pass :: free       => fst_query_free         !< \copydoc fst_query_free
    end type fst_query

    !> Must match exactly the fst_query_options struct from C code
    type, bind(c), private :: fst_query_options_c
        private
        integer(C_INT32_T) :: ip1_all = 0
        integer(C_INT32_T) :: ip2_all = 0
        integer(C_INT32_T) :: ip3_all = 0
        integer(C_INT32_T) :: stamp_norun = 0
        integer(C_INT32_T) :: skip_filter = 0
        integer(C_INT32_T) :: skip_grid_descriptors = 0
    end type fst_query_options_c


contains

    !> Retrieve the C_PTR to c_self
    pure function fst24_file_get_c_ptr(this) result(ptr)
        implicit none
        class(fst_file), intent(in), target :: this
        type(C_PTR) :: ptr
        ptr = this % file_ptr
    end function fst24_file_get_c_ptr

    !> Check whether the file at the given path is a valid standard file
    !> \return .true. if the given path is a valid standard file, .false. otherwise
    function fst24_file_is_valid(filename) result(is_valid)
        implicit none
        character(len=*), intent(in) :: filename
        logical :: is_valid

        integer(C_INT32_T) :: c_is_valid

        is_valid = .false.
        c_is_valid = fst24_is_valid(trim(filename) // achar(0))
        if (c_is_valid == 1) is_valid = .true.
    end function fst24_file_is_valid

    !> Check whether this file is open
    function fst24_file_is_open(this) result(is_open)
        implicit none
        class(fst_file), intent(in) :: this !< fst24_file instance
        logical :: is_open !< Whether this file is open

        integer(C_INT32_T) :: c_is_open

        is_open = .false.

        c_is_open = fst24_is_open(this % file_ptr)
        if (c_is_open == 1) is_open = .true.
    end function fst24_file_is_open

    !> \return Name of the file if open, an empty string otherwise
    function fst24_file_get_name(this) result(name)
        use rmn_libc, only: c_strlen
        implicit none

        class(fst_file), intent(in) :: this
        character(len = :), allocatable :: name

        integer :: strlen
        type(C_PTR) :: c_name

        if (this % is_open()) then
            c_name = fst24_file_name(this % file_ptr)
            strlen = c_strlen(c_name)
            block
                character(kind=C_CHAR, len=strlen), pointer :: fptr
                call c_f_pointer(c_name, fptr)
                name = fptr(1:strlen)
            end block
        else
            name = ''
        end if
    end function fst24_file_get_name


    !> \copybrief fst24_open
    function fst24_file_open(this, filename, options) result(could_open)
        class(fst_file),intent(inout)          :: this     !< fst_file instance. Must not be an already-open file
        character(len=*), intent(in)           :: filename !< Name of the file we want to open
        character(len=*), intent(in), optional :: options  !< Additional options to pass

        logical :: could_open  !< Whether we were able to open the file
        character(len=:), allocatable :: c_options

        could_open = .false.
        if (this % is_open()) then
            call lib_log(APP_LIBFST, APP_ERROR, "You need to close file before opening a new one with the same object")
            return
        end if

        if (present(options)) then
            c_options = options // achar(0)
        else
            c_options = 'RND+RSF+R/O' // achar(0)    ! Open a read-only RSF file by default
        end if
        this % file_ptr = fst24_open(trim(filename)//achar(0), c_options)
        could_open = this % is_open()
    end function fst24_file_open

    !> \copybrief fst24_open_link_c
    function fst24_file_open_and_link(this, filenames) result(success)
        implicit none
        class(fst_file), intent(inout) :: this !< fst_file instance to use. Must not be open already
        character(len=*), dimension(:), intent(in) :: filenames   !< Name of the files we want to open and link
        logical :: success !< Whether we could open any file

        type(c_ptr), dimension(:), allocatable, target :: filenames_c
        character(len=MAX_PATH_LEN), dimension(:), allocatable, target :: local_names
        integer :: num_names
        integer :: i

        success = .false.

        if (this % is_open()) then
            write(app_msg, '("You need to close file before opening a new one with the same object. Filename ", A)') &
                this % get_name()
            call lib_log(APP_LIBFST, APP_ERROR, app_msg)
            return
        end if

        num_names = size(filenames)
        allocate(filenames_c(num_names))
        allocate(local_names(num_names))

        do i = 1, num_names
            local_names(i) = trim(filenames(i)) // c_null_char
            filenames_c(i) = c_loc(local_names(i))
        end do

        this % file_ptr = fst24_open_link_c(filenames_c, num_names)

        deallocate(filenames_c)
        deallocate(local_names)

        success = this % is_open()
        if (success) this % is_link_only = .true.
    end function fst24_file_open_and_link

    !> \copybrief fst24_close
    function fst24_file_close(this) result(could_close)
        implicit none
        class(fst_file), intent(inout) :: this  !< fst_file instance we want to close
        logical :: could_close                  !< Whether we were actually able to close it

        integer(C_INT32_T) :: c_could_close
        could_close = .false.

        if (this % is_link_only) then
            c_could_close = fst24_close_unlink_c(this % file_ptr)
        else
            c_could_close = fst24_close(this % file_ptr)
        end if

        this % file_ptr = c_null_ptr
        this % is_link_only = .false.
        if (c_could_close == 1) could_close = .true.
    end function fst24_file_close

    !> \copybrief fst24_close_unlink_c
    function fst24_file_close_unlink(this) result(could_close)
        implicit none
        class(fst_file), intent(inout) :: this  !< fst_file instance of link we want to close
        logical :: could_close                  !< Whether we were actually able to close it

        integer(C_INT32_T) :: c_could_close
        could_close = .false.
        c_could_close = fst24_close_unlink_c(this % file_ptr)

        this % file_ptr = c_null_ptr
        if (c_could_close == 1) could_close = .true.
    end function fst24_file_close_unlink

    !> \copybrief fst24_get_num_records
    !> \return Number of record in file (including linked files). 0 if file is invalid or not open.
    function fst24_file_get_num_records(this) result(num_records)
        implicit none
        class(fst_file), intent(in) :: this
        integer(C_INT64_T) :: num_records
        num_records = fst24_get_num_records(this % file_ptr)
    end function fst24_file_get_num_records

    !> \copybrief fst24_get_unit
    !> \return Unit of the file if open, 0 otherwise
    function fst24_file_get_unit(this) result(status)
        implicit none
        class(fst_file), intent(in) :: this

        integer(C_INT32_T) :: status

        status = fst24_get_unit(this % file_ptr)
    end function fst24_file_get_unit

    !> \return .true. if the file is of type RSF, .false. if XDF or if not open
    function fst24_file_is_rsf(this) result(is_rsf)
        implicit none
        class(fst_file), intent(in) :: this
        logical :: is_rsf
        integer(C_INT32_T) :: status
        status = fst24_is_rsf(this % file_ptr)
        is_rsf = .false.
        if (status > 0) is_rsf = .true.
    end function fst24_file_is_rsf

    !> \return The name of the backend used by this file (e.g. "RSF", "XDF"), an empty string if not open
    function fst24_file_backend_name(this) result(name)
        use rmn_libc, only: c_strlen
        implicit none

        class(fst_file), intent(in) :: this
        character(len = :), allocatable :: name

        integer :: strlen
        type(C_PTR) :: c_name

        c_name = fst24_backend_name(this % file_ptr)
        if (c_associated(c_name)) then
            strlen = c_strlen(c_name)
            block
                character(kind=C_CHAR, len=strlen), pointer :: fptr
                call c_f_pointer(c_name, fptr)
                name = fptr(1:strlen)
            end block
        else
            name = ''
        end if
    end function fst24_file_backend_name

    !> \copybrief fst24_read
    !> \return .true. if we found a record, .false. if not or if error
    function fst24_file_read(this, record, data,                                                                    &
            dateo, datev, data_type, data_bits, pack_bits, ni, nj, nk,                                              &
            deet, npas, ip1, ip2, ip3, ig1, ig2, ig3, ig4, typvar, grtyp, nomvar, etiket, metadata,                 &
            ip1_all, ip2_all, ip3_all, stamp_norun, skip_filter, skip_grid_descriptors) result(found)
        implicit none
        class(fst_file), intent(inout) :: this
        type(fst_record), intent(inout) :: record !< Information of the record found. Left unchanged if nothing found

        !> Where to put the data being read. Can also be specified by setting the
        !> `data` attribute of the record being read.
        type(C_PTR), intent(in), optional :: data

        integer(C_INT32_T), intent(in), optional :: dateo, datev
        integer(C_INT32_T), intent(in), optional :: data_type, data_bits, pack_bits, ni, nj, nk
        integer(C_INT32_T), intent(in), optional :: deet, npas, ip1, ip2, ip3, ig1, ig2, ig3, ig4
        character(len=*),   intent(in), optional :: typvar
        character(len=*),   intent(in), optional :: grtyp
        character(len=*),   intent(in), optional :: nomvar
        character(len=*),   intent(in), optional :: etiket
        logical, intent(in), optional :: ip1_all, ip2_all, ip3_all !< Whether we want to match any IP encoding
        logical, intent(in), optional :: stamp_norun !< Whether validitydate contians run number in last 3 bit
        logical, intent(in), optional :: skip_filter !< Whether to bypass the global file filter (excdes)
        logical, intent(in), optional :: skip_grid_descriptors !< Whether to ignore grid descriptor records
        type(meta), intent(in), optional :: metadata
        logical :: found

        type(fst_query) :: query

        found = .false.

        if (present(data)) record % data = data

        query = this % new_query(dateo, datev, data_type, data_bits, pack_bits, ni, nj, nk, deet, npas,             &
                                 ip1, ip2, ip3, ig1, ig2, ig3, ig4, typvar, grtyp, nomvar, etiket,                  &
                                 metadata, ip1_all, ip2_all, ip3_all, stamp_norun, skip_filter, skip_grid_descriptors)
        if (.not. query % is_valid()) return
        found = query % read_next(record)
        call query % free()

    end function fst24_file_read

    function fst24_file_find_one(this, record,                                                                    &
            dateo, datev, data_type, data_bits, pack_bits, ni, nj, nk,                                              &
            deet, npas, ip1, ip2, ip3, ig1, ig2, ig3, ig4, typvar, grtyp, nomvar, etiket, metadata,                 &
            ip1_all, ip2_all, ip3_all, stamp_norun, skip_filter, skip_grid_descriptors) result(found)
        class(fst_file), intent(inout) :: this
        type(fst_record), intent(inout) :: record !< Information of the record found. Left unchanged if nothing found

        integer(C_INT32_T), intent(in), optional :: dateo, datev
        integer(C_INT32_T), intent(in), optional :: data_type, data_bits, pack_bits, ni, nj, nk
        integer(C_INT32_T), intent(in), optional :: deet, npas, ip1, ip2, ip3, ig1, ig2, ig3, ig4
        character(len=*),   intent(in), optional :: typvar
        character(len=*),   intent(in), optional :: grtyp
        character(len=*),   intent(in), optional :: nomvar
        character(len=*),   intent(in), optional :: etiket
        logical, intent(in), optional :: ip1_all, ip2_all, ip3_all !< Whether we want to match any IP encoding
        logical, intent(in), optional :: stamp_norun !< Whether validitydate contians run number in last 3 bit
        logical, intent(in), optional :: skip_filter !< Whether to bypass the global file filter (excdes)
        logical, intent(in), optional :: skip_grid_descriptors !< Whether to ignore grid descriptor records
        type(meta), intent(in), optional :: metadata

        logical :: found

        type(fst_query) :: query

        query = this % new_query(dateo, datev, data_type, data_bits, pack_bits, ni, nj, nk, deet, npas,             &
                                 ip1, ip2, ip3, ig1, ig2, ig3, ig4, typvar, grtyp, nomvar, etiket,                  &
                                 metadata, ip1_all, ip2_all, ip3_all, stamp_norun, skip_filter, skip_grid_descriptors)
        if (.not. query % is_valid()) return
        found = query % find_next(record)
        call query % free()
    end function fst24_file_find_one

    !> \copybrief fst24_get_record_by_index
    !> \return .true. if we got the record, .false. if error
    function fst24_file_get_record_by_index(this, index, record) result(success)
        implicit none
        class(fst_file), intent(in) :: this
        integer(C_INT32_T) :: index
        type(fst_record), intent(inout) :: record
        logical :: success

        integer(C_INT32_T) :: c_status

        success = .false.

        c_status = fst24_get_record_by_index(this % file_ptr, index, record % get_c_ptr())
        if (c_status <= 0) return

        call record % from_c_self()
        success = .true.
    end function fst24_file_get_record_by_index

    !> \copybrief fst24_new_query
    !> \return A valid fst_query if the inputs are valid (open file, OK criteria struct), an invalid query otherwise
    function fst24_file_new_query(this,                                                                             &
            dateo, datev, data_type, data_bits, pack_bits, ni, nj, nk,                                              &
            deet, npas, ip1, ip2, ip3, ig1, ig2, ig3, ig4, typvar, grtyp, nomvar, etiket, metadata,                 &
            ip1_all, ip2_all, ip3_all, stamp_norun, skip_filter, skip_grid_descriptors) result(query)
        implicit none
        class(fst_file), intent(in) :: this
        integer(C_INT32_T), intent(in), optional :: dateo, datev
        integer(C_INT32_T), intent(in), optional :: data_type, data_bits, pack_bits, ni, nj, nk
        integer(C_INT32_T), intent(in), optional :: deet, npas, ip1, ip2, ip3, ig1, ig2, ig3, ig4
        character(len=*),   intent(in), optional :: typvar
        character(len=*),   intent(in), optional :: grtyp
        character(len=*),   intent(in), optional :: nomvar
        character(len=*),   intent(in), optional :: etiket
        logical, intent(in), optional :: ip1_all, ip2_all, ip3_all !< Whether we want to match any IP encoding
        logical, intent(in), optional :: stamp_norun !< Whether validitydate contians run number in last 3 bit
        logical, intent(in), optional :: skip_filter !< Whether to bypass the global file filter (excdes)
        logical, intent(in), optional :: skip_grid_descriptors !< Whether to ignore grid descriptor records
        type(meta), intent(in), optional :: metadata
        type(fst_query) :: query

        type(fst_record_c), target :: criteria
        type(fst_query_options_c), target :: options

        ! Criteria
        if (present(dateo)) criteria % dateo = dateo
        if (present(datev)) criteria % datev = datev
        if (present(data_type)) criteria % data_type = data_type
        if (present(data_bits)) criteria % data_bits = data_bits
        if (present(pack_bits)) criteria % pack_bits = pack_bits
        if (present(ni)) criteria % ni = ni
        if (present(nj)) criteria % nj = nj
        if (present(nk)) criteria % nk = nk
        if (present(deet)) criteria % deet = deet
        if (present(npas)) criteria % npas = npas
        if (present(ip1)) criteria % ip1 = ip1
        if (present(ip2)) criteria % ip2 = ip2
        if (present(ip3)) criteria % ip3 = ip3
        if (present(ig1)) criteria % ig1 = ig1
        if (present(ig2)) criteria % ig2 = ig2
        if (present(ig3)) criteria % ig3 = ig3
        if (present(ig4)) criteria % ig4 = ig4
        if (present(typvar)) call strncpy_f2c(typvar, criteria % typvar, 3)
        if (present(grtyp)) call strncpy_f2c(grtyp, criteria % grtyp, 2)
        if (present(nomvar)) call strncpy_f2c(nomvar, criteria % nomvar, 5)
        if (present(etiket)) call strncpy_f2c(etiket, criteria % etiket, 13)
        ! if (present(metadata)) criteria % metadata = metadata % json_obj

        ! Options
        if (present(ip1_all)) then
            if (ip1_all) options % ip1_all = 1
        end if
        if (present(ip2_all)) then
            if (ip2_all) options % ip2_all = 1
        end if
        if (present(ip3_all)) then
            if (ip3_all) options % ip3_all = 1
        end if
        if (present(stamp_norun)) then
            if (stamp_norun) options % stamp_norun = 1
        end if
        if (present(skip_filter)) then
            if (skip_filter) options % skip_filter = 1
        end if
        if (present(skip_grid_descriptors)) then
            if (skip_grid_descriptors) options % skip_grid_descriptors = 1
        end if

        query % query_ptr = fst24_new_query(this % file_ptr, c_loc(criteria), c_loc(options))

    end function fst24_file_new_query

    !> \copybrief fst24_find_next
    !> \return .true. if we found a record, .false. if not or if error
    function fst_query_find_next(this, record) result(found)
        implicit none
        class(fst_query), intent(inout) :: this             !< Query we are using for the search
        type(fst_record), intent(inout), optional :: record !< Information of the record found. Left unchanged if nothing found
        type(C_PTR) :: c_record
        logical :: found

        integer(C_INT32_T) :: c_result

        c_record= C_NULL_PTR;
        if (present(record)) then
            c_record = record % get_c_ptr()
        end if

        found = .false.
        c_result = fst24_find_next(this % query_ptr, c_record)

        if (c_result > 0) then
            if (present(record)) call record % from_c_self()
            ! call record % print()
            found = .true.
        end if
    end function fst_query_find_next

    !> \copybrief fst24_find_all
    !> \return Number of records found, up to size(records)
    function fst_query_find_all(this, records) result(num_found)
        implicit none
        class(fst_query), intent(inout) :: this     !< Query used for the search
        !> [in,out] Array where the records found will be put. On ly number of matches returned if not present.
        !> We stop searching after we found enough records to fill it.
        type(fst_record), dimension(:), intent(inout), optional :: records
        integer(C_INT32_T) :: num_found

        integer(C_INT32_T) :: max_num_records
        integer :: i

        num_found = 0

        call this % rewind()

        max_num_records = 2147483647
        if (present(records)) then
           max_num_records = size(records)
        endif

        do i = 1, max_num_records
            if (present(records)) then
               if (.not. this % find_next(records(i))) return
            else
               if (.not. this % find_next()) return
            endif
            num_found = num_found + 1
        end do
    end function fst_query_find_all

    !> \copybrief fst24_find_count
    !> \return Number of records found
    function fst_query_find_count(this) result(num_found)
        implicit none
        class(fst_query), intent(inout) :: this     !< Query used for the search
        integer(C_INT32_T) :: num_found

        num_found = fst24_find_count(this % query_ptr)
    end function fst_query_find_count

    !> \copybrief fst24_read_next
    !> \return .true. if we read a record, .false. if none found or if error
    function fst_query_read_next(this, record) result(found)
        implicit none
        class(fst_query), intent(inout) :: this     !< Query used for the search
        type(fst_record), intent(inout) :: record   !< Record that was read (left unchanged if nothing was found)
        logical :: found

        integer(C_INT32_T) :: c_result

        found = .false.

        call record % make_c_self()
        c_result = fst24_read_next(this % query_ptr, record % get_c_ptr())

        if (c_result > 0) then
            call record % from_c_self()
            found = .true.
        end if
    end function fst_query_read_next

    !> \copybrief fst24_write
    !> \return Whether the write was successful
    function fst24_file_write(this, record, data, rewrite) result(success)
        implicit none
        class(fst_file),  intent(inout) :: this     !< File where we want to write
        type(fst_record), intent(inout) :: record   !< Record we want to write
        integer, intent(in), optional   :: rewrite  !< Whether we want to overwrite YES, skip SKIP or write again NO an existing record (default NO)
        logical :: success

        !> Where to get the data being written (optional). Can also be specified by setting the
        !> `data` attribute of the record being read.
        type(C_PTR), intent(in), optional :: data

        type(C_PTR) :: prev_data
        integer(C_INT32_T) :: c_rewrite, c_status

        success = .false.

        if (present(data)) then
           prev_data = record % data
           record % data = data
        endif

        call record % make_c_self()

        c_rewrite = 0
        if (present(rewrite)) then
            c_rewrite = rewrite
        end if

        c_status = fst24_write(this % file_ptr, record % get_c_ptr(), c_rewrite)

        if (present(data)) then
           record % data = prev_data
           call record % make_c_self()
        endif

        if (c_status > 0) success = .true.
    end function fst24_file_write

    !> \copybrief fst24_flush
    !> \return Whether the underlying call was successful
    function fst24_file_flush(this) result(success)
        implicit none
        class(fst_file), intent(inout) :: this
        logical :: success

        integer(C_INT32_T) :: c_status

        success = .false.
        c_status = fst24_flush(this % file_ptr)
        if (c_status >= 0) success = .true.
    end function fst24_file_flush

    !> \copybrief fst24_print_summary
    !> All optional parameters are booleans determining whether we print the corresponding field.
    subroutine fst24_file_print_summary(this,                                                                       &
            dateo, datev, dateo_stamp, level, data_type, siz, nijk,                                                 &
            deet, npas, ip1, ip2, ip3, decoded_ip, grid_info, ig1234, typvar, nomvar, etiket, metadata, in_fields)
        implicit none
        class(fst_file), intent(in) :: this
        logical, intent(in), optional :: dateo, datev, dateo_stamp, level, data_type, siz, nijk
        logical, intent(in), optional :: deet, npas, ip1, ip2, ip3, decoded_ip, grid_info, ig1234
        logical, intent(in), optional :: typvar, nomvar, etiket, metadata
        type(fst_record_fields), intent(in), target, optional :: in_fields

        type(fst_record_fields), target :: fields
        integer(C_INT32_T) :: c_status

        if (present(in_fields)) then
            fields = in_fields
        else
            fields = fst24_make_fields(dateo=dateo, datev=datev, dateo_stamp=dateo_stamp, level=level,                &
                                   data_type=data_type, siz=siz, nijk=nijk, deet=deet, npas=npas, ip1=ip1, ip2=ip2, ip3=ip3, &
                                   decoded_ip=decoded_ip, grid_info=grid_info, ig1234=ig1234, typvar=typvar,            &
                                   nomvar=nomvar, etiket=etiket, metadata=metadata)
        end if
        c_status = fst24_print_summary(this % file_ptr, c_loc(fields))
    end subroutine fst24_file_print_summary

    !> Link the given list of files together, so that they are treated as one for the purpose
    !> of searching and reading. Once linked, the user can use the first file in the list
    !> as a replacement for all the given files.
    !>
    !> Thread safety: This function may be called concurrently on two sets of fst_file objects *if and only if* the
    !> two sets do not overlap. It is OK if two different fst_file objects refer to the same file on disk (i.e. the file
    !> has been opened more than once).
    !>
    !> *Note*: Some librmn functions and some tools may still make use of the `iun` from the fst98 interface. In order to
    !> be backward-compatible with these functions and tools, we also perform a link of the files with that interface.
    !> That old fstlnk itself is *not* thread-safe and may not work if there are several sets of linked files. This
    !> means that if you concurrently create several lists of linked files, they might not work as intended if these
    !> lists are accessed through the first file's iun.
    !>
    !> *Note*: The `intent(in)` is slightly lying. The array itself will not be modified, but the linked files will.
    !> \return Whether the linking was successful
    function fst24_link(files) result(success)
        implicit none
        type(fst_file), dimension(:), intent(in) :: files
        logical :: success

        type(C_PTR), dimension(size(files)), target :: c_files
        integer(C_INT32_T) :: num_files, max_num_files
        integer(C_INT32_T) :: c_status
        integer :: i

        success = .false.

        max_num_files = size(files)
        num_files = 0
        do i = 1, max_num_files
            if (files(i) % is_open()) then
                num_files = num_files + 1
                c_files(num_files) = files(i) % file_ptr
            end if
        end do

        if (num_files == 0) then
            call Lib_Log(APP_LIBFST, APP_ERROR, 'Not enough open files to be able to link')
            return
        end if

        c_status = fst24_link_c(c_loc(c_files(1)), num_files)
        if (c_status > 0) success = .true.
    end function fst24_link

    !> Unlink files that are linked into the given file
    !> \return Whether the unlinking was successful
    function fst24_file_unlink(this) result(success)
        implicit none
        class(fst_file), intent(inout) :: this !< File to unlink. Must be the first in the list when linking occurred
        logical :: success

        integer(C_INT32_T) :: c_status

        success = .false.
        c_status = fst24_unlink(this % file_ptr)
        if (c_status > 0) success = .true.
    end function fst24_file_unlink

    !> \copydoc c_fsteof
    !> Only works with sequential files
    function fst24_file_eof(this) result(status)
        implicit none
        class(fst_file), intent(inout) :: this

        integer(C_INT32_T) :: status

        status = c_fsteof(fst24_get_unit(this % file_ptr))
    end function fst24_file_eof

    !> \copydoc c_fstweo
    !> Only works with sequential files
    function fst24_file_weo(this,level) result(status)
        implicit none
        class(fst_file), intent(inout) :: this
        integer, intent(in) :: level

        integer(C_INT32_T) :: status

        status = c_fstweo(fst24_get_unit(this % file_ptr), level)
    end function fst24_file_weo

    !> \copydoc c_fstrwd
    !> Only works with sequential files
    function fst24_file_rwd(this) result(status)
        implicit none
        class(fst_file), intent(inout) :: this

        integer(C_INT32_T) :: status

        status = c_fstrwd(fst24_get_unit(this % file_ptr))
    end function fst24_file_rwd

    pure function fst_query_is_valid(this) result(is_valid)
        implicit none
        class(fst_query), intent(in) :: this
        logical :: is_valid
        integer(C_INT32_T) :: is_valid_c
        is_valid = .false.
        if (c_associated(this % query_ptr)) then
            is_valid_c = fst24_query_is_valid(this % query_ptr)
            if (is_valid_c == 1) is_valid = .true.
        end if
    end function fst_query_is_valid

    !> \copydoc fst24_rewind_search
    subroutine fst_query_rewind(this)
        implicit none
        class(fst_query), intent(inout) :: this
        integer(C_INT32_T) :: c_status
        if (this % is_valid()) c_status = fst24_rewind_search(this % query_ptr)
    end subroutine fst_query_rewind

    !> \copydoc fst24_query_free
    subroutine fst_query_free(this)
        implicit none
        class(fst_query), intent(inout) :: this
        if (c_associated(this % query_ptr)) then
            call fst24_query_free(this % query_ptr)
            this % query_ptr = c_null_ptr
        end if
    end subroutine fst_query_free

    function fst24_is_default_query_options_valid() result(is_valid)
        implicit none
        logical :: is_valid

        integer(C_INT32_T) :: c_status
        type(fst_query_options_c), target :: to_compare

        is_valid = .false.

        c_status = fst24_validate_default_query_options(c_loc(to_compare), storage_size(to_compare, kind = int64) / 8_int64)
        if (c_status == 0) is_valid = .true.

        if (.not. is_valid) then
            call Lib_Log(APP_LIBFST, APP_ERROR, 'Default FST query options struct is not valid, check your library versions!')
        end if
    end function fst24_is_default_query_options_valid
end module rmn_fst24
