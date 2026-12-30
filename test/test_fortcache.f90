program test_fortcache
    !! Acceptance tests from PLAN.md, driving the fortcache executable and the
    !! real gfortran through a private cache directory.
    use, intrinsic :: iso_c_binding, only: c_long_long
    use fortcache_os, only: PATH_LEN, os_run, os_stat, os_is_file, os_mkdir_p, &
        os_rmtree, os_getcwd, os_pid, os_unlink, os_symlink
    implicit none

    character(len=PATH_LEN) :: exe, root, cwd, cache
    integer :: failures

    failures = 0
    call locate_executable(exe)
    if (len_trim(exe) == 0) then
        print '(a)', 'test_fortcache: fortcache executable not found (set FORTCACHE_EXE)'
        stop 1
    end if
    call os_getcwd(cwd)
    write (root, '(a,i0)') '/var/tmp/fortcache-test-', os_pid()
    call reset(root)
    cache = trim(root)//'/cache'
    call set_env('FORTCACHE_DIR', cache)
    ! fortsched's RAM tier stays on, private to this test, which corrupts blobs.
    call set_env('FX_CACHE_RAM_DIR', trim(cache)//'/ram')

    call test_rebuild_hits()
    call test_changes_miss()
    call test_interface_reuse()
    call test_warnings_and_failures()
    call test_passthrough()
    call test_masquerade()
    call test_other_folder()
    call test_statements()
    call test_environment()

    if (os_rmtree(trim(root))) continue
    if (failures > 0) then
        print '(i0,a)', failures, ' failure(s)'
        stop 1
    end if
    print '(a)', 'test_fortcache: all checks passed'

contains

    subroutine test_rebuild_hits()
        character(len=PATH_LEN) :: d
        character(len=:), allocatable :: err
        integer(c_long_long) :: before, after
        integer :: misses

        d = project('rebuild')
        call write_module(d, 'a.f90', 'hi', 'print *, "hi"')
        call write_file(trim(d)//'/b.f90', 'program p'//nl()//'use m'//nl()// &
            'call hi()'//nl()//'end program')
        call build_pair(d)
        call expect(link_and_run(d) == ' hi', 'first build runs')
        call expect(stats('misses') == 2, 'first build misses twice')
        call expect(disk_records() == 0, 'new results stay in RAM, not on disk')
        before = mtime(trim(d)//'/mod/m.mod')
        call remove_objects(d)
        call build_pair(d)
        call expect(stats('hits') == 2, 'identical rebuild hits twice')
        call expect(disk_records() == 2, 'reused results reach the disk')
        call expect(link_and_run(d) == ' hi', 'restored objects link and run')
        after = mtime(trim(d)//'/mod/m.mod')
        call expect(before == after, 'unchanged module file keeps its time')
        call os_unlink(trim(d)//'/mod/m.mod')
        call remove_objects(d)
        call build_pair(d)
        call expect(os_is_file(trim(d)//'/mod/m.mod'), 'a hit restores a missing .mod')
        ! Truncated store blobs, as a crash without fsync may leave them.
        call write_file(trim(root)//'/tear.sh', 'find "$1" -path "*blobs*" -type f | '// &
            'while read -r f; do chmod u+w "$f"; printf x > "$f"; done')
        if (run_in(root, [character(len=PATH_LEN) :: '/bin/sh', trim(root)//'/tear.sh', &
            trim(cache)], err) /= 0) stop 2
        misses = stats('misses')
        call remove_objects(d)
        call build_pair(d)
        call expect(stats('misses') == misses + 2, 'a torn entry is a miss')
        call expect(link_and_run(d) == ' hi', 'a torn entry is recompiled correctly')
    end subroutine test_rebuild_hits

    subroutine test_changes_miss()
        character(len=PATH_LEN) :: d
        integer :: h, m

        d = project('changes')
        call write_file(trim(d)//'/inc.h', 'integer, parameter :: k = 1')
        call write_file(trim(d)//'/c.F90', 'subroutine c(x)'//nl()// &
            'include "inc.h"'//nl()//'integer :: x'//nl()// &
            '#ifdef BIG'//nl()//'x = 100 * k'//nl()//'#else'//nl()// &
            'x = k'//nl()//'#endif'//nl()//'end subroutine')
        call compile(d, 'c.F90', '')
        m = stats('misses')
        call compile(d, 'c.F90', '')
        h = stats('hits')
        call compile(d, 'c.F90', '-DBIG')
        call expect(stats('misses') == m + 1, 'a new define misses')
        call compile(d, 'c.F90', '-O2')
        call expect(stats('misses') == m + 2, 'a new flag misses')
        call write_file(trim(d)//'/inc.h', 'integer, parameter :: k = 2')
        call compile(d, 'c.F90', '')
        call expect(stats('misses') == m + 3, 'a changed include misses')
        call write_file(trim(d)//'/c.F90', 'subroutine c(x)'//nl()// &
            'integer :: x'//nl()//'x = 7'//nl()//'end subroutine')
        call compile(d, 'c.F90', '')
        call expect(stats('misses') == m + 4, 'a changed source misses')
        call expect(stats('hits') == h, 'no change counted as hit')
    end subroutine test_changes_miss

    subroutine test_interface_reuse()
        character(len=PATH_LEN) :: d
        integer :: h, m

        d = project('interface')
        call write_module(d, 'a.f90', 'hi', 'print *, "one"')
        call write_file(trim(d)//'/b.f90', 'program p'//nl()//'use m'//nl()// &
            'call hi()'//nl()//'end program')
        call build_pair(d)
        h = stats('hits')
        m = stats('misses')
        call write_module(d, 'a.f90', 'hi', 'print *, "two"')
        call build_pair(d)
        call expect(stats('misses') == m + 1 .and. stats('hits') == h + 1, &
            'a body edit recompiles the module and reuses its user')
        call expect(link_and_run(d) == ' two', 'the edited body is linked')
        call write_module(d, 'a.f90', 'hello', 'print *, "three"')
        call write_file(trim(d)//'/b.f90', 'program p'//nl()//'use m'//nl()// &
            'call hello()'//nl()//'end program')
        m = stats('misses')
        call build_pair(d)
        call expect(stats('misses') == m + 2, 'an interface edit recompiles users')
    end subroutine test_interface_reuse

    subroutine test_warnings_and_failures()
        character(len=PATH_LEN) :: d
        character(len=:), allocatable :: err
        integer :: m, status

        d = project('diagnostics')
        call write_file(trim(d)//'/w.f90', 'subroutine w()'//nl()// &
            'integer :: unused'//nl()//'end subroutine')
        call compile(d, 'w.f90', '-Wall')
        call os_unlink(trim(d)//'/w.o')
        status = run_in(d, [character(len=PATH_LEN) :: exe, 'gfortran', '-Wall', &
            '-c', 'w.f90', '-o', 'w.o'], err)
        call expect(status == 0 .and. index(err, 'unused') > 0, &
            'a hit replays the warning')
        call write_file(trim(d)//'/bad.f90', 'subroutine bad('//nl()//'end')
        m = stats('misses')
        status = run_in(d, [character(len=PATH_LEN) :: exe, 'gfortran', '-c', &
            'bad.f90', '-o', 'bad.o'], err)
        call expect(status /= 0, 'a failing compile fails')
        status = run_in(d, [character(len=PATH_LEN) :: exe, 'gfortran', '-c', &
            'bad.f90', '-o', 'bad.o'], err)
        call expect(status /= 0 .and. stats('misses') == m + 2, &
            'a failed compile is not stored')
    end subroutine test_warnings_and_failures

    subroutine test_passthrough()
        character(len=PATH_LEN) :: d
        character(len=:), allocatable :: err
        integer :: p, status

        d = project('passthrough')
        call write_file(trim(d)//'/main.f90', 'program main'//nl()// &
            'print *, "linked"'//nl()//'end program')
        p = stats('not cacheable')
        status = run_in(d, [character(len=PATH_LEN) :: exe, 'gfortran', &
            'main.f90', '-o', 'main'], err)
        call expect(status == 0 .and. os_is_file(trim(d)//'/main'), &
            'compile and link in one step passes through')
        call expect(stats('not cacheable') == p + 1, 'passthrough is counted')
    end subroutine test_passthrough

    subroutine test_masquerade()
        !! A link named like the compiler finds the real one behind itself on
        !! PATH, and FORTCACHE_COMPILER names a compiler by full path.
        character(len=PATH_LEN) :: d, link, folder
        character(len=:), allocatable :: err
        integer :: h, status

        d = project('masquerade')
        folder = real_gfortran()
        folder = folder(:index(folder, '/', back=.true.) - 1)
        if (.not. os_mkdir_p(trim(d)//'/bin')) stop 2
        link = trim(d)//'/bin/gfortran'
        if (.not. os_symlink('nowhere', trim(link))) stop 2
        call expect(os_symlink(trim(exe), trim(link)), 'a link is replaced')
        call write_file(trim(d)//'/s.f90', 'subroutine s()'//nl()//'end subroutine')
        status = run_in(d, [character(len=PATH_LEN) :: 'env', &
            'PATH='//trim(d)//'/bin:'//trim(folder)//':/usr/bin:/bin', 'gfortran', &
            '-c', 's.f90', '-o', 's.o'], err)
        h = stats('hits')
        status = run_in(d, [character(len=PATH_LEN) :: 'env', &
            'PATH='//trim(d)//'/bin:'//trim(folder)//':/usr/bin:/bin', 'gfortran', &
            '-c', 's.f90', '-o', 's.o'], err)
        call expect(status == 0 .and. stats('hits') == h + 1, &
            'a link named gfortran caches through the real gfortran')
        status = run_in(d, [character(len=PATH_LEN) :: 'env', &
            'FORTCACHE_COMPILER='//trim(real_gfortran()), trim(link), &
            '-c', 's.f90', '-o', 's.o'], err)
        call expect(status == 0 .and. stats('hits') == h + 2, &
            'FORTCACHE_COMPILER names the compiler behind a link')
    end subroutine test_masquerade

    subroutine test_other_folder()
        !! The same sources in two folders, with debug information and a
        !! preprocessed file, give one result. A name of the folder in an
        !! argument keeps the results apart.
        character(len=PATH_LEN) :: d(2)
        character(len=:), allocatable :: err
        integer :: i, m, h, status

        do i = 1, 2
            d(i) = project('folder'//achar(iachar('0') + i))
            call write_module(d(i), 'a.F90', 'hi', 'print *, "hi", __LINE__')
            call write_file(trim(d(i))//'/part.inc', 'integer :: k')
            call write_file(trim(d(i))//'/b.f90', 'program p'//nl()//'use m'//nl()// &
                'include "part.inc"'//nl()//'call hi()'//nl()//'end program')
        end do
        m = stats('misses')
        h = stats('hits')
        do i = 1, 2
            call compile_local(d(i), 'a.F90', '-Jmod')
            call compile_local(d(i), 'b.f90', '-Imod')
        end do
        call expect(stats('misses') == m + 2 .and. stats('hits') == h + 2, &
            'a second folder reuses the results of the first')
        status = run_in(root, [character(len=PATH_LEN) :: 'grep', '-l', trim(d(1)), &
            trim(d(2))//'/a.o', trim(d(2))//'/b.o'], err)
        call expect(status == 1, 'no object names the first folder')
        m = stats('misses')
        do i = 1, 2
            call compile_local(d(i), 'b.f90', '-I'//trim(d(i))//'/mod')
        end do
        call expect(stats('misses') == m + 2, 'an argument with the folder is kept apart')
        ! The include changes in one folder only.
        call write_file(trim(d(2))//'/part.inc', 'integer :: k, l')
        m = stats('misses')
        i = 2
        call compile_local(d(i), 'b.f90', '-Imod')
        call expect(stats('misses') == m + 1, 'its own include file counts')
    end subroutine test_other_folder

    subroutine test_statements()
        !! A module file counts wherever its use statement stands.
        character(len=PATH_LEN) :: d
        character(len=*), parameter :: spellings(4) = [character(len=48) :: &
            'use other; use m', 'use &'//achar(10)//' & m', &
            '  USE, non_intrinsic :: M ! module', achar(9)//'use m, only: hi']
        integer :: i, m

        d = project('statements')
        call write_file(trim(d)//'/other.f90', 'module other'//nl()//'end module')
        call compile(d, 'other.f90', '')
        do i = 1, size(spellings)
            call write_module(d, 'a.f90', 'hi', 'print *, 1')
            call compile(d, 'a.f90', '')
            call write_file(trim(d)//'/b.f90', 'program p'//nl()// &
                trim(spellings(i))//nl()//'call hi()'//nl()//'end program')
            call compile(d, 'b.f90', '-I'//trim(d)//'/mod')
            ! Another interface of m with the same call.
            call write_file(trim(d)//'/a.f90', 'module m'//nl()//'contains'//nl()// &
                'subroutine hi(k)'//nl()//'integer, optional :: k'//nl()// &
                'end subroutine'//nl()//'end module')
            call compile(d, 'a.f90', '')
            m = stats('misses')
            call compile(d, 'b.f90', '-I'//trim(d)//'/mod')
            call expect(stats('misses') == m + 1, 'a new interface counts for "'// &
                trim(spellings(i))//'"')
        end do
    end subroutine test_statements

    subroutine test_environment()
        !! What the compiler takes from its surroundings separates results.
        character(len=PATH_LEN) :: d
        character(len=:), allocatable :: err
        integer :: m, i, status

        d = project('environment')
        call write_file(trim(d)//'/s.f90', 'subroutine s()'//nl()//'end subroutine')
        call compile(d, 's.f90', '')
        m = stats('misses')
        do i = 1, 2
            status = run_in(d, [character(len=PATH_LEN) :: 'env', &
                'COMPILER_PATH='//trim(d), exe, 'gfortran', &
                '-c', 's.f90', '-J', trim(d)//'/mod', '-o', 's.o'], err)
        end do
        call expect(status == 0 .and. stats('misses') == m + 1, &
            'COMPILER_PATH separates results')
    end subroutine test_environment

    function real_gfortran() result(path)
        character(len=PATH_LEN) :: path
        character(len=:), allocatable :: err, out
        integer :: status

        status = run_in(root, [character(len=PATH_LEN) :: '/bin/sh', '-c', &
            'command -v gfortran'], err, out)
        path = out
    end function real_gfortran

    ! ---- helpers ----

    function project(name) result(d)
        character(len=*), intent(in) :: name
        character(len=PATH_LEN) :: d

        d = trim(root)//'/'//name
        call reset(d)
        if (.not. os_mkdir_p(trim(d)//'/mod')) stop 2
    end function project

    subroutine write_module(d, file, proc, body)
        character(len=*), intent(in) :: d, file, proc, body

        call write_file(trim(d)//'/'//file, 'module m'//nl()//'contains'//nl()// &
            'subroutine '//proc//'()'//nl()//body//nl()//'end subroutine'//nl()// &
            'end module')
    end subroutine write_module

    subroutine build_pair(d)
        character(len=*), intent(in) :: d

        call compile(d, 'a.f90', '')
        call compile(d, 'b.f90', '-I'//trim(d)//'/mod')
    end subroutine build_pair

    subroutine compile(d, source, flag)
        character(len=*), intent(in) :: d, source, flag
        character(len=:), allocatable :: err
        character(len=PATH_LEN), allocatable :: argv(:)
        integer :: status, dot

        dot = index(source, '.', back=.true.)
        if (len_trim(flag) > 0) then
            argv = [character(len=PATH_LEN) :: exe, 'gfortran', trim(flag), '-c', &
                source, '-J', trim(d)//'/mod', '-o', source(1:dot - 1)//'.o']
        else
            argv = [character(len=PATH_LEN) :: exe, 'gfortran', '-c', source, &
                '-J', trim(d)//'/mod', '-o', source(1:dot - 1)//'.o']
        end if
        status = run_in(d, argv, err)
        if (status /= 0) then
            print '(a)', 'compile failed: '//source//' '//err
            failures = failures + 1
        end if
    end subroutine compile

    subroutine compile_local(d, source, flag)
        !! With relative names and debug information, as fpm does.
        character(len=*), intent(in) :: d, source, flag
        character(len=:), allocatable :: err
        integer :: status

        status = run_in(d, [character(len=PATH_LEN) :: exe, 'gfortran', '-g', &
            '-c', source, flag, '-o', source(1:1)//'.o'], err)
        call expect(status == 0, 'compiles '//source//' '//err)
    end subroutine compile_local

    function link_and_run(d) result(output)
        character(len=*), intent(in) :: d
        character(len=:), allocatable :: output, err
        integer :: status

        status = run_in(d, [character(len=PATH_LEN) :: 'gfortran', 'a.o', 'b.o', &
            '-o', 'p'], err)
        output = ''
        if (status /= 0) return
        status = run_in(d, [character(len=PATH_LEN) :: './p'], err, output)
    end function link_and_run

    integer function run_in(d, argv, err, out) result(status)
        !! Run argv in directory d through /bin/sh to set the working directory.
        character(len=*), intent(in) :: d, argv(:)
        character(len=:), allocatable, intent(out) :: err
        character(len=:), allocatable, intent(out), optional :: out
        character(len=PATH_LEN), allocatable :: sh(:)
        character(len=:), allocatable :: cmd
        integer :: i

        cmd = 'cd '''//trim(d)//''' && exec'
        do i = 1, size(argv)
            cmd = cmd//' '''//trim(argv(i))//''''
        end do
        sh = [character(len=PATH_LEN) :: '/bin/sh', '-c', cmd]
        status = os_run(sh, trim(root)//'/out.txt', trim(root)//'/err.txt')
        err = read_file(trim(root)//'/err.txt')
        if (present(out)) out = trim_newline(read_file(trim(root)//'/out.txt'))
    end function run_in

    integer function disk_records() result(n)
        !! Action records in the disk tier.
        character(len=:), allocatable :: out, err
        integer :: ios

        n = -1
        if (run_in(root, [character(len=PATH_LEN) :: '/bin/sh', '-c', &
            'find "$0" -path "*actions/sha256/*" -type f ! -name "*.*" | wc -l', &
            trim(cache)//'/store'], err, out) /= 0) return
        read (out, *, iostat=ios) n
    end function disk_records

    integer function stats(label) result(n)
        character(len=*), intent(in) :: label
        character(len=:), allocatable :: text, err
        integer :: p, ios

        n = -1
        if (run_in(root, [character(len=PATH_LEN) :: exe, '--stats'], err, text) /= 0) &
            return
        p = index(text, label//' ')
        if (p == 0) return
        read (text(p + len(label):), *, iostat=ios) n
    end function stats

    subroutine remove_objects(d)
        character(len=*), intent(in) :: d

        call os_unlink(trim(d)//'/a.o')
        call os_unlink(trim(d)//'/b.o')
        call os_unlink(trim(d)//'/p')
    end subroutine remove_objects

    integer(c_long_long) function mtime(path)
        character(len=*), intent(in) :: path
        integer(c_long_long) :: size
        logical :: ok

        call os_stat(path, size, mtime, ok)
        if (.not. ok) mtime = -1
    end function mtime

    subroutine expect(condition, label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label

        if (condition) then
            print '(a)', 'PASS '//label
        else
            print '(a)', 'FAIL '//label
            failures = failures + 1
        end if
    end subroutine expect

    subroutine locate_executable(path)
        character(len=PATH_LEN), intent(out) :: path
        character(len=PATH_LEN) :: candidates(2)
        integer :: i

        call get_environment_variable('FORTCACHE_EXE', path)
        if (len_trim(path) > 0) return
        call os_getcwd(cwd)
        candidates = [character(len=PATH_LEN) :: trim(cwd)//'/build/fo/bin/fortcache', &
            trim(cwd)//'/build/fo/app/fortcache']
        do i = 1, size(candidates)
            if (os_is_file(candidates(i))) then
                path = candidates(i)
                return
            end if
        end do
        path = ''
    end subroutine locate_executable

    subroutine reset(d)
        character(len=*), intent(in) :: d

        if (.not. os_rmtree(trim(d))) stop 2
        if (.not. os_mkdir_p(trim(d))) stop 2
    end subroutine reset

    subroutine set_env(name, value)
        use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
        character(len=*), intent(in) :: name, value
        interface
            integer(c_int) function setenv(n, v, o) bind(C, name='setenv')
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: n(*), v(*)
                integer(c_int), value :: o
            end function setenv
        end interface

        if (setenv(trim(name)//c_null_char, trim(value)//c_null_char, 1_c_int) /= 0) &
            stop 2
    end subroutine set_env

    subroutine write_file(path, text)
        character(len=*), intent(in) :: path, text
        integer :: unit

        open (newunit=unit, file=path, status='replace', action='write')
        write (unit, '(a)') text
        close (unit)
    end subroutine write_file

    function read_file(path) result(text)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: text
        integer :: unit, ios, n

        text = ''
        open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) return
        inquire (unit=unit, size=n)
        if (n > 0) then
            deallocate (text)
            allocate (character(len=n) :: text)
            read (unit, iostat=ios) text
        end if
        close (unit)
    end function read_file

    function trim_newline(text) result(out)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: out

        out = text
        do while (len(out) > 0)
            if (out(len(out):len(out)) /= achar(10)) exit
            out = out(1:len(out) - 1)
        end do
    end function trim_newline

    character(len=1) function nl()
        nl = achar(10)
    end function nl

end program test_fortcache
