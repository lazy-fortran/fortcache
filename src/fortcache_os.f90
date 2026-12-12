module fortcache_os
    !! Fortran face of the C OS layer.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, c_null_char
    implicit none
    private

    integer, parameter, public :: PATH_LEN = 4096

    public :: os_realpath, os_stat, os_is_file, os_executable, os_getcwd
    public :: os_exec, os_run, os_cat, os_append, os_mkdir_p, os_rmtree
    public :: os_unlink, os_pid, pack_argv, os_symlink

    interface
        integer(c_int) function c_realpath(path, out, cap) bind(C, name='fc_realpath')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            character(kind=c_char), intent(out) :: out(*)
            integer(c_int), value :: cap
        end function c_realpath
        integer(c_int) function c_stat(path, size, mtime, is_file) &
                bind(C, name='fc_stat')
            import :: c_char, c_int, c_long_long
            character(kind=c_char), intent(in) :: path(*)
            integer(c_long_long), intent(out) :: size, mtime
            integer(c_int), intent(out) :: is_file
        end function c_stat
        integer(c_int) function c_executable(path) bind(C, name='fc_executable')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
        end function c_executable
        integer(c_int) function c_getcwd(out, cap) bind(C, name='fc_getcwd')
            import :: c_char, c_int
            character(kind=c_char), intent(out) :: out(*)
            integer(c_int), value :: cap
        end function c_getcwd
        integer(c_int) function c_exec(path, packed, n) bind(C, name='fc_exec')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*), packed(*)
            integer(c_int), value :: n
        end function c_exec
        integer(c_int) function c_run(path, packed, n, out_path, err_path) &
                bind(C, name='fc_run')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*), packed(*)
            integer(c_int), value :: n
            character(kind=c_char), intent(in) :: out_path(*), err_path(*)
        end function c_run
        integer(c_int) function c_cat(path, fd) bind(C, name='fc_cat')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: fd
        end function c_cat
        integer(c_int) function c_append(path, text) bind(C, name='fc_append')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*), text(*)
        end function c_append
        integer(c_int) function c_mkdir_p(path) bind(C, name='fc_mkdir_p')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
        end function c_mkdir_p
        integer(c_int) function c_rmtree(path) bind(C, name='fc_rmtree')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
        end function c_rmtree
        integer(c_int) function c_unlink(path) bind(C, name='fc_unlink')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
        end function c_unlink
        integer(c_int) function c_symlink(target, link) bind(C, name='fc_symlink')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: target(*), link(*)
        end function c_symlink
        integer(c_int) function c_pid() bind(C, name='fc_pid')
            import :: c_int
        end function c_pid
    end interface

contains

    function cstr(text) result(c)
        character(len=*), intent(in) :: text
        character(kind=c_char, len=len_trim(text) + 1) :: c

        c = trim(text)//c_null_char
    end function cstr

    subroutine os_realpath(path, resolved, ok)
        character(len=*), intent(in) :: path
        character(len=PATH_LEN), intent(out) :: resolved
        logical, intent(out) :: ok
        character(kind=c_char) :: buf(PATH_LEN)
        integer :: i

        resolved = ''
        ok = c_realpath(cstr(path), buf, int(PATH_LEN, c_int)) == 0
        if (.not. ok) return
        do i = 1, PATH_LEN
            if (buf(i) == c_null_char) exit
            resolved(i:i) = buf(i)
        end do
    end subroutine os_realpath

    subroutine os_stat(path, size, mtime_ns, ok)
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(out) :: size, mtime_ns
        logical, intent(out) :: ok
        integer(c_int) :: is_file

        ok = c_stat(cstr(path), size, mtime_ns, is_file) == 0
    end subroutine os_stat

    logical function os_is_file(path)
        character(len=*), intent(in) :: path
        integer(c_long_long) :: size, mtime
        integer(c_int) :: is_file

        os_is_file = .false.
        if (c_stat(cstr(path), size, mtime, is_file) == 0) os_is_file = is_file == 1
    end function os_is_file

    logical function os_executable(path)
        character(len=*), intent(in) :: path

        os_executable = c_executable(cstr(path)) /= 0
    end function os_executable

    subroutine os_getcwd(cwd)
        character(len=PATH_LEN), intent(out) :: cwd
        character(kind=c_char) :: buf(PATH_LEN)
        integer :: i

        cwd = ''
        if (c_getcwd(buf, int(PATH_LEN, c_int)) /= 0) return
        do i = 1, PATH_LEN
            if (buf(i) == c_null_char) exit
            cwd(i:i) = buf(i)
        end do
    end subroutine os_getcwd

    function pack_argv(argv) result(packed)
        !! NUL-separated argument block for the C layer.
        character(len=*), intent(in) :: argv(:)
        character(kind=c_char, len=:), allocatable :: packed
        integer :: i

        packed = ''
        do i = 1, size(argv)
            packed = packed//trim(argv(i))//c_null_char
        end do
        packed = packed//c_null_char
    end function pack_argv

    integer function os_exec(path, argv) result(err)
        character(len=*), intent(in) :: path, argv(:)

        err = c_exec(cstr(path), pack_argv(argv), int(size(argv), c_int))
    end function os_exec

    integer function os_run(path, argv, out_path, err_path) result(status)
        character(len=*), intent(in) :: path, argv(:), out_path, err_path

        status = c_run(cstr(path), pack_argv(argv), int(size(argv), c_int), &
            cstr(out_path), cstr(err_path))
    end function os_run

    subroutine os_cat(path, fd)
        character(len=*), intent(in) :: path
        integer, intent(in) :: fd
        integer(c_int) :: rc

        rc = c_cat(cstr(path), int(fd, c_int))
    end subroutine os_cat

    subroutine os_append(path, text)
        character(len=*), intent(in) :: path, text
        integer(c_int) :: rc

        rc = c_append(cstr(path), text//c_null_char)
    end subroutine os_append

    logical function os_mkdir_p(path)
        character(len=*), intent(in) :: path

        os_mkdir_p = c_mkdir_p(cstr(path)) == 0
    end function os_mkdir_p

    logical function os_rmtree(path)
        character(len=*), intent(in) :: path

        os_rmtree = c_rmtree(cstr(path)) == 0
    end function os_rmtree

    subroutine os_unlink(path)
        character(len=*), intent(in) :: path
        integer(c_int) :: rc

        rc = c_unlink(cstr(path))
    end subroutine os_unlink

    logical function os_symlink(target, link)
        character(len=*), intent(in) :: target, link

        os_symlink = c_symlink(cstr(target), cstr(link)) == 0
    end function os_symlink

    integer function os_pid()
        os_pid = c_pid()
    end function os_pid

end module fortcache_os
