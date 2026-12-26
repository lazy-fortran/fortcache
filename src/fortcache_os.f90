module fortcache_os
    !! Files and programs for fortcache, in terms of fortstd. Names are blank
    !! padded, and a failure is told by a logical or a nonzero number.
    use, intrinsic :: iso_c_binding, only: c_long_long
    use, intrinsic :: iso_fortran_env, only: int64, output_unit, error_unit
    use fortstd_program, only: job_t, stream_t, program_result_t, program_run, &
        program_replace, environment_copy, environment_set, STREAM_SAME, STREAM_FILE
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_info, file_open, file_close, &
        file_lock, file_write_at, file_read_all, file_remove, file_is_program, &
        folder_create, folder_remove_tree, link_create, name_rename, name_resolve, &
        system_process_id, KIND_FILE, OPEN_READ_WRITE, OPEN_WRITE, CREATE_IF_MISSING, &
        CREATE_OR_EMPTY
    implicit none
    private

    integer, parameter, public :: PATH_LEN = 4096

    public :: os_realpath, os_stat, os_is_file, os_executable, os_getcwd, os_exec, &
        os_run, os_cat, os_append, os_mkdir_p, os_rmtree, os_unlink, os_symlink, os_rename, &
        os_pid

contains

    subroutine os_realpath(path, resolved, ok)
        character(len=*), intent(in) :: path
        character(len=PATH_LEN), intent(out) :: resolved
        logical, intent(out) :: ok
        character(len=:), allocatable :: whole
        type(status_t) :: status

        call name_resolve(trim(path), whole, status)
        resolved = whole
        ok = status%ok() .and. len(whole) <= PATH_LEN
    end subroutine os_realpath

    subroutine os_stat(path, size, mtime_ns, ok)
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(out) :: size, mtime_ns
        logical, intent(out) :: ok
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(trim(path), info, status)
        size = info%size
        mtime_ns = info%modified
        ok = status%ok()
    end subroutine os_stat

    logical function os_is_file(path)
        character(len=*), intent(in) :: path
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(trim(path), info, status)
        os_is_file = status%ok() .and. info%kind == KIND_FILE
    end function os_is_file

    logical function os_executable(path)
        character(len=*), intent(in) :: path

        os_executable = file_is_program(trim(path))
    end function os_executable

    subroutine os_getcwd(cwd)
        character(len=PATH_LEN), intent(out) :: cwd
        logical :: ok

        call os_realpath('.', cwd, ok)
        if (.not. ok) cwd = ''
    end subroutine os_getcwd

    subroutine make_job(argv, job)
        character(len=*), intent(in) :: argv(:)
        type(job_t), intent(out) :: job
        integer :: i

        job%program = trim(argv(1))
        do i = 2, size(argv)
            call job%arguments%push(trim(argv(i)))
        end do
        job%input = stream_t(STREAM_SAME)
        job%terminal = .true.
    end subroutine make_job

    subroutine os_exec(argv)
        !! Become the program argv(1). Returns only when that fails.
        character(len=*), intent(in) :: argv(:)
        type(job_t) :: job
        type(status_t) :: status

        call make_job(argv, job)
        call program_replace(job, status)
    end subroutine os_exec

    integer function os_run(argv, out_path, err_path, variable, value) result(code)
        !! Exit code of the program argv(1), 127 when it did not start. Its
        !! output goes to the files. variable is set to value for it.
        character(len=*), intent(in) :: argv(:), out_path, err_path
        character(len=*), intent(in), optional :: variable, value
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status, closing
        type(string_list_t) :: environment

        code = 127
        call make_job(argv, job)
        if (present(variable) .and. present(value)) then
            call environment_copy(environment)
            call environment_set(environment, variable, value)
            job%environment = environment
        end if
        job%output%kind = STREAM_FILE
        job%error%kind = STREAM_FILE
        call file_open(job%output%file, trim(out_path), OPEN_WRITE, status, &
            creation=CREATE_OR_EMPTY)
        if (.not. status%ok()) return
        call file_open(job%error%file, trim(err_path), OPEN_WRITE, status, &
            creation=CREATE_OR_EMPTY)
        if (status%ok()) then
            call program_run(job, result, status)
            if (status%ok()) code = result%exit_code
            call file_close(job%error%file, closing)
        end if
        call file_close(job%output%file, closing)
    end function os_run

    subroutine os_cat(path, unit)
        !! Copy a file to standard output or error.
        character(len=*), intent(in) :: path
        integer, intent(in) :: unit
        character(len=:), allocatable :: text
        type(status_t) :: status

        call file_read_all(trim(path), text, status)
        if (.not. status%ok() .or. len(text) == 0) return
        write (unit, '(a)', advance='no') text
        flush (unit)
    end subroutine os_cat

    subroutine os_append(path, text)
        !! Under a lock, because compilers run side by side.
        character(len=*), intent(in) :: path, text
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status

        call file_open(file, trim(path), OPEN_READ_WRITE, status, &
            creation=CREATE_IF_MISSING)
        if (.not. status%ok()) return
        call file_lock(file, status, wait=.true.)
        if (status%ok()) call file_info(file, info, status)
        if (status%ok()) call file_write_at(file, info%size, text, &
            len(text, int64), status)
        call file_close(file, status)
    end subroutine os_append

    logical function os_mkdir_p(path)
        character(len=*), intent(in) :: path
        type(status_t) :: status

        call folder_create(trim(path), status, parents=.true.)
        os_mkdir_p = status%ok()
    end function os_mkdir_p

    logical function os_rmtree(path)
        character(len=*), intent(in) :: path
        type(status_t) :: status

        call folder_remove_tree(trim(path), status)
        os_rmtree = status%ok()
    end function os_rmtree

    subroutine os_unlink(path)
        character(len=*), intent(in) :: path
        type(status_t) :: status

        call file_remove(trim(path), status)
    end subroutine os_unlink

    logical function os_symlink(target, link)
        !! An existing link is replaced in one step: a build may be using it.
        character(len=*), intent(in) :: target, link
        character(len=PATH_LEN) :: temporary
        type(status_t) :: status

        write (temporary, '(a,a,i0)') trim(link), '.', os_pid()
        call link_create(trim(target), trim(temporary), status)
        if (status%ok()) call name_rename(trim(temporary), trim(link), status, &
            replace=.true.)
        os_symlink = status%ok()
    end function os_symlink

    subroutine os_rename(from, to)
        character(len=*), intent(in) :: from, to
        type(status_t) :: status

        call name_rename(trim(from), trim(to), status, replace=.true.)
    end subroutine os_rename

    integer function os_pid()
        os_pid = system_process_id()
    end function os_pid

end module fortcache_os
