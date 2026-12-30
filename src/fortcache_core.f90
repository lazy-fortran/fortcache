module fortcache_core
    !! One wrapped compiler invocation: resolve the compiler, key the inputs,
    !! restore a stored result or compile and store it.
    use, intrinsic :: iso_c_binding, only: c_long_long
    use, intrinsic :: iso_fortran_env, only: int64, output_unit, error_unit
    use fortcache_os, only: PATH_LEN, os_realpath, os_stat, os_is_file, &
        os_executable, os_getcwd, os_exec, os_run, os_cat, os_append, os_mkdir_p, &
        os_rmtree, os_unlink, os_rename, os_pid
    use fortcache_args, only: invocation_t, parse_invocation
    use fortcache_compiler, only: location_free_compile, compiler_environment_key, &
        native_cpu_flags, host_cpu_key, driver_preinclude_key
    use fortcache_includes, only: include_closure, include_closure_t, &
        source_dir_modules_digest
    use fortcache_scan, only: scan_t, scan_init, scan_file
    use fortstd_hash, only: sha256_file, sha256_string
    use fortstd_string, only: string_list_t
    use fortstd_system, only: system_name
    use fortsched_immutable_manifest, only: immutable_tree_entry_t
    use fortsched_immutable_store, only: immutable_store_blob_path
    use fortsched_tiered_store, only: tiered_read_store, tiered_write_store, tiered_key, &
        tiered_flush, TIER_NONE
    use fortsched_action_result_store, only: action_result_store_t, &
        action_result_store_init, action_result_store_policy, &
        action_result_lookup, action_result_publish_files, &
        action_result_materialize_blob, action_result_evict, &
        action_result_evict_stats_t
    implicit none
    private

    character(len=*), parameter :: SELF = 'fortcache'
    character(len=*), parameter :: KEY_SCHEMA = 'fortcache-key-2'

    public :: fortcache_main, cache_dir, find_compiler

contains

    subroutine fortcache_main(argv0, args, status)
        character(len=*), intent(in) :: argv0, args(:)
        integer, intent(out) :: status
        character(len=PATH_LEN) :: name, compiler, named
        integer :: first

        name = basename(argv0)
        first = 1
        if (trim(name) == SELF) then
            if (size(args) == 0) then
                call usage()
                status = 2
                return
            end if
            select case (trim(args(1)))
            case ('--stats', '-s')
                call print_stats()
                status = 0
                return
            case ('--clear', '-C')
                status = merge(0, 1, os_rmtree(trim(cache_dir())))
                return
            case ('--evict')
                call evict_now(status)
                return
            case ('--help', '-h')
                call usage()
                status = 0
                return
            end select
            name = args(1)
            first = 2
        end if
        call get_environment_variable('FORTCACHE_COMPILER', named)
        ! A masquerading link may stand for a compiler outside PATH.
        if (first == 1 .and. len_trim(named) > 0 .and. &
            basename(named) == trim(name)) then
            call find_compiler(named, compiler)
        else
            call find_compiler(name, compiler)
        end if
        if (len_trim(compiler) == 0) then
            write (error_unit, '(a)') 'fortcache: compiler not found: '//trim(name)
            status = 127
            return
        end if
        call compile(compiler, args(first:), status)
        ! A result reused here goes to the disk, and evictions found due run.
        call tiered_flush()
    end subroutine fortcache_main

    subroutine usage()
        write (error_unit, '(a)') &
            'usage: fortcache COMPILER [ARGS...] | --stats | --clear | --evict', &
            '   or: invoke through a link named like the compiler (gfortran)'
    end subroutine usage

    function cache_dir() result(dir)
        character(len=PATH_LEN) :: dir
        character(len=PATH_LEN) :: home

        call get_environment_variable('FORTCACHE_DIR', dir)
        if (len_trim(dir) > 0) return
        call get_environment_variable('XDG_CACHE_HOME', home)
        if (len_trim(home) > 0) then
            dir = trim(home)//'/fortcache'
            return
        end if
        call get_environment_variable('HOME', home)
        dir = trim(home)//'/.cache/fortcache'
    end function cache_dir

    subroutine find_compiler(name, compiler)
        !! A path is used as given. A bare name is the first match on PATH that
        !! is not fortcache itself (a masquerading link).
        character(len=*), intent(in) :: name
        character(len=PATH_LEN), intent(out) :: compiler
        character(len=32768) :: path_var
        character(len=PATH_LEN) :: candidate, resolved
        integer :: start, colon
        logical :: ok

        compiler = ''
        if (index(name, '/') > 0) then
            call os_realpath(name, resolved, ok)
            if (ok .and. basename(resolved) /= SELF) compiler = name
            return
        end if
        call get_environment_variable('PATH', path_var)
        start = 1
        do while (start <= len_trim(path_var))
            colon = index(path_var(start:), ':')
            if (colon == 0) then
                candidate = path_var(start:len_trim(path_var))
                start = len_trim(path_var) + 1
            else
                candidate = path_var(start:start + colon - 2)
                start = start + colon
            end if
            if (len_trim(candidate) == 0) candidate = '.'
            candidate = trim(candidate)//'/'//trim(name)
            if (.not. os_executable(candidate)) cycle
            call os_realpath(candidate, resolved, ok)
            if (.not. ok .or. basename(resolved) == SELF) cycle
            compiler = candidate
            return
        end do
    end subroutine find_compiler

    subroutine compile(compiler, args, status)
        character(len=*), intent(in) :: compiler, args(:)
        integer, intent(out) :: status
        type(invocation_t) :: inv
        type(action_result_store_t) :: store
        character(len=PATH_LEN) :: dir, work, disable, disk_root
        character(len=64) :: key
        logical :: ok, hit
        integer :: tier, ierr

        call get_environment_variable('FORTCACHE_DISABLE', disable)
        call parse_invocation(args, inv)
        dir = cache_dir()
        if (len_trim(disable) > 0 .and. trim(disable) /= '0') inv%cacheable = .false.
        if (.not. inv%cacheable) then
            call record(dir, 'p')
            call passthrough(compiler, args, status)
            return
        end if
        if (.not. os_mkdir_p(trim(dir)//'/tmp')) then
            call passthrough(compiler, args, status)
            return
        end if
        write (work, '(a,i0)') trim(dir)//'/tmp/', os_pid()
        ok = os_rmtree(trim(work)) .and. os_mkdir_p(trim(work))
        if (ok) call open_store(dir, store, ok)
        if (ok) call compute_key(compiler, inv, work, dir, key, ok)
        if (.not. ok) then
            ok = os_rmtree(trim(work))
            call record(dir, 'p')
            call passthrough(compiler, args, status)
            return
        end if
        ! RAM tier first, the disk tier for results reused before (fortsched tiers).
        disk_root = trim(dir)//'/store'
        hit = .false.
        call tiered_read_store(trim(disk_root), key, .true., store, tier, ierr)
        if (tier /= TIER_NONE) call restore(store, &
            tiered_key(trim(disk_root), store, key), inv, work, hit)
        if (hit) then
            call record(dir, 'h')
            status = 0
        else
            call record(dir, 'm')
            call tiered_write_store(trim(disk_root), store, ierr)
            if (ierr == 0) then
                call compile_and_store(store, tiered_key(trim(disk_root), store, key), &
                    compiler, inv, work, status)
            else
                call passthrough(compiler, args, status)
            end if
        end if
        ok = os_rmtree(trim(work))
    end subroutine compile

    subroutine passthrough(compiler, args, status)
        character(len=*), intent(in) :: compiler, args(:)
        integer, intent(out) :: status
        character(len=PATH_LEN), allocatable :: argv(:)

        allocate (argv(size(args) + 1))
        argv(1) = compiler
        argv(2:) = args
        call os_exec(argv)
        write (error_unit, '(a)') 'fortcache: cannot run '//trim(compiler)
        status = 127
    end subroutine passthrough

    subroutine open_store(dir, store, ok)
        character(len=*), intent(in) :: dir
        type(action_result_store_t), intent(out) :: store
        logical, intent(out) :: ok
        integer :: ierr
        character(len=8) :: sync

        ! Like ccache, no fsync: a lost entry costs a recompile, and restores
        ! verify each file's hash. FORTCACHE_SYNC=1 restores the barriers.
        call get_environment_variable('FORTCACHE_SYNC', sync)
        call action_result_store_policy( &
            max_bytes=env_size('FORTCACHE_MAX_SIZE', 10_int64 * 1024_int64**3), &
            max_age_seconds=env_size('FORTCACHE_MAX_AGE', 30_int64 * 86400_int64), &
            durable=len_trim(sync) > 0 .and. trim(sync) /= '0')
        call action_result_store_init(store, trim(dir)//'/store', ierr)
        ok = ierr == 0
    end subroutine open_store

    subroutine compute_key(compiler, inv, work, dir, key, ok)
        character(len=*), intent(in) :: compiler, work, dir
        type(invocation_t), intent(inout) :: inv
        character(len=64), intent(out) :: key
        logical, intent(out) :: ok
        character(len=:), allocatable :: text
        character(len=PATH_LEN) :: scanned, cwd, version, called_from
        character(len=1) :: no_chain(0)
        type(include_closure_t) :: closure
        character(len=64) :: digest
        type(scan_t) :: s
        integer :: ierr, i

        key = ''
        call compiler_identity(compiler, dir, work, version, ok)
        if (.not. ok) return
        call os_getcwd(cwd)
        call get_environment_variable('PWD', called_from)
        inv%location_free = .false.
        if (location_free_compile(inv%flags, inv%tokens, trim(inv%source), &
            trim(cwd))) then
            ! The folder may have a second name through a symbolic link.
            if (len_trim(called_from) == 0) called_from = cwd
            inv%location_free = index(inv%key_args//trim(inv%source), &
                trim(called_from)) == 0
        end if
        text = KEY_SCHEMA//achar(10)//'compiler '//trim(version)//achar(10)// &
            'environment '//compiler_environment_key()//achar(10)// &
            'args '//inv%key_args//'source-path '//trim(inv%source)//achar(10)
        if (native_cpu_flags(inv%flags)) text = text//'cpu '//host_cpu_key()//achar(10)
        if (.not. inv%location_free) text = text//'cwd '//trim(cwd)//achar(10)
        inv%folder = cwd
        scanned = inv%source
        if (inv%preprocess) then
            scanned = trim(work)//'/preprocessed.f90'
            call preprocess(compiler, inv, scanned, work, ok)
            if (.not. ok) return
        end if
        call sha256_file(trim(scanned), digest, ierr)
        ok = ierr == 0
        if (.not. ok) return
        text = text//'source '//digest//achar(10)
        call scan_init(s)
        call scan_file(trim(scanned), inv%fixed_form, s, ok)
        if (.not. ok) return
        call include_closure(trim(scanned), trim(cwd), inv%incdirs, no_chain, .false., &
            closure, source_dir=trim(dirname(inv%source)))
        text = text//'includes '//closure%digest//achar(10)
        do while (len(closure%files) > 0)
            i = index(closure%files, achar(10))
            call scan_file(closure%files(:i - 1), inv%fixed_form, s, ok)
            if (.not. ok) return
            closure%files = closure%files(i + 1:)
        end do
        text = text//'source-directory-modules '// &
            source_dir_modules_digest(trim(dirname(inv%source)))//achar(10)
        do i = 1, size(s%uses)
            if (any(s%defines == trim(s%uses(i))//'.mod')) cycle
            call key_module_file(inv, 'use', trim(s%uses(i))//'.mod', text, ok)
            if (.not. ok) return
        end do
        do i = 1, size(s%ancestors)
            call key_module_file(inv, 'ancestor', s%ancestors(i), text, ok)
            if (.not. ok) return
        end do
        do i = 1, size(s%defines)
            text = text//'defines '//trim(s%defines(i))//achar(10)
        end do
        key = sha256_string(text)
        call keep_outputs(inv, s)
    end subroutine compute_key

    subroutine keep_outputs(inv, s)
        !! Stash the defined module files on the invocation for publishing.
        type(invocation_t), intent(inout) :: inv
        type(scan_t), intent(in) :: s
        integer :: i

        inv%outputs = ''
        do i = 1, size(s%defines)
            inv%outputs = inv%outputs//trim(s%defines(i))//achar(10)
            ! A module with separate procedures also writes m.smod.
            if (index(s%defines(i), '.mod') > 0 .and. index(s%defines(i), '@') == 0) &
                inv%outputs = inv%outputs//s%defines(i)(1:index(s%defines(i), '.mod') - 1)// &
                '.smod'//achar(10)
        end do
    end subroutine keep_outputs

    subroutine compiler_identity(compiler, dir, work, identity, ok)
        !! Version and content of the compiler's driver and of the header it
        !! adds. The first two are remembered under its path, size and time.
        character(len=*), intent(in) :: compiler, dir, work
        character(len=PATH_LEN), intent(out) :: identity
        logical, intent(out) :: ok
        character(len=PATH_LEN) :: resolved, memo, version, stamp
        character(len=PATH_LEN) :: argv(2)
        character(len=64) :: content, header
        type(string_list_t) :: command
        integer(c_long_long) :: size, mtime
        integer :: unit, ios

        identity = ''
        call os_realpath(compiler, resolved, ok)
        if (.not. ok) return
        call os_stat(resolved, size, mtime, ok)
        if (.not. ok) return
        write (stamp, '(a,1x,i0,1x,i0)') trim(resolved), size, mtime
        memo = trim(dir)//'/compilers/'//sha256_string(trim(stamp))
        version = ''
        content = ''
        open (newunit=unit, file=trim(memo), status='old', action='read', iostat=ios)
        if (ios == 0) then
            read (unit, '(a)', iostat=ios) content
            if (ios == 0) read (unit, '(a)', iostat=ios) version
            close (unit)
        end if
        if (len_trim(version) == 0) then
            call sha256_file(trim(resolved), content, ios)
            ok = ios == 0
            if (.not. ok) return
            argv(1) = compiler
            argv(2) = '-dumpfullversion'
            ok = os_run(argv, trim(work)//'/version', trim(work)//'/version.err') == 0
            if (.not. ok) return
            open (newunit=unit, file=trim(work)//'/version', status='old', &
                action='read', iostat=ios)
            if (ios == 0) then
                read (unit, '(a)', iostat=ios) version
                close (unit)
            end if
            ok = len_trim(version) > 0
            if (.not. ok) return
            if (os_mkdir_p(trim(dir)//'/compilers')) call write_memo()
        end if
        call command%push(trim(compiler))
        call driver_preinclude_key(command, content, trim(dir)//'/compilers', header)
        identity = trim(version)//' '//content//' '//header

    contains

        subroutine write_memo()
            !! Renamed into place: another compiler may be reading it.
            character(len=PATH_LEN) :: temporary

            write (temporary, '(a,a,i0)') trim(memo), '.', os_pid()
            open (newunit=unit, file=trim(temporary), status='replace', &
                action='write', iostat=ios)
            if (ios /= 0) return
            write (unit, '(a)') content, trim(version)
            close (unit)
            call os_rename(temporary, memo)
        end subroutine write_memo

    end subroutine compiler_identity

    subroutine preprocess(compiler, inv, output, work, ok)
        character(len=*), intent(in) :: compiler, output, work
        type(invocation_t), intent(in) :: inv
        logical, intent(out) :: ok
        character(len=PATH_LEN), allocatable :: argv(:)
        integer :: n

        n = size(inv%pp_args)
        allocate (argv(n + 5))
        argv(1) = compiler
        argv(2:n + 1) = inv%pp_args
        argv(n + 2) = '-E'
        argv(n + 3) = '-o'
        argv(n + 4) = output
        ! The text would name the folder.
        argv(n + 5) = '-fno-working-directory'
        ok = os_run(argv, trim(work)//'/pp.out', trim(work)//'/pp.err') == 0
    end subroutine preprocess

    subroutine key_module_file(inv, label, file, text, ok)
        type(invocation_t), intent(in) :: inv
        character(len=*), intent(in) :: label, file
        character(len=:), allocatable, intent(inout) :: text
        logical, intent(out) :: ok
        character(len=PATH_LEN), allocatable :: dirs(:)
        character(len=PATH_LEN) :: candidate
        character(len=64) :: digest
        integer :: j, ierr
        logical :: found

        ok = .true.
        found = .false.
        call search_dirs(inv, inv%moddir, dirs)
        do j = 1, size(dirs)
            candidate = join(dirs(j), file)
            if (.not. os_is_file(candidate)) cycle
            call sha256_file(trim(candidate), digest, ierr)
            ok = ierr == 0
            if (.not. ok) return
            text = text//label//' '//trim(candidate)//' '//digest//achar(10)
            found = .true.
        end do
        if (.not. found) text = text//label//' '//trim(file)//' -'//achar(10)
    end subroutine key_module_file

    subroutine search_dirs(inv, first, dirs)
        type(invocation_t), intent(in) :: inv
        character(len=*), intent(in) :: first
        character(len=PATH_LEN), allocatable, intent(out) :: dirs(:)
        integer :: i, n

        n = size(inv%incdirs)
        allocate (dirs(n + 2))
        dirs(1) = first
        dirs(2) = '.'
        do i = 1, n
            dirs(i + 2) = inv%incdirs(i)
        end do
    end subroutine search_dirs

    subroutine restore(store, key, inv, work, hit)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: key, work
        type(invocation_t), intent(in) :: inv
        logical, intent(out) :: hit
        type(immutable_tree_entry_t), allocatable :: entries(:)
        character(len=64) :: result_id, existing
        character(len=PATH_LEN) :: target
        integer :: ierr, i, stdout_at, stderr_at

        hit = .false.
        call action_result_lookup(store, key, entries, result_id, ierr)
        if (ierr /= 0 .or. .not. allocated(entries)) return
        stdout_at = 0
        stderr_at = 0
        do i = 1, size(entries)
            select case (entries(i)%role)
            case ('object')
                target = inv%object
            case ('module')
                if (.not. os_mkdir_p(trim(inv%moddir))) return
                target = join(inv%moddir, entries(i)%path)
                ! An unchanged interface keeps its file and modification time.
                if (os_is_file(target)) then
                    call sha256_file(trim(target), existing, ierr)
                    if (ierr == 0 .and. existing == entries(i)%object_id) cycle
                end if
            case ('stdout')
                stdout_at = i
                target = trim(work)//'/stdout'
            case ('stderr')
                stderr_at = i
                target = trim(work)//'/stderr'
            case default
                return
            end select
            call action_result_materialize_blob(store, entries(i)%object_id, &
                trim(target), entries(i)%mode, ierr)
            if (ierr /= 0) then
                call purge_damaged(store, entries)
                return
            end if
            ! An entry torn by a crash of a non-syncing writer is a miss.
            call sha256_file(trim(target), existing, ierr)
            if (ierr /= 0 .or. existing /= entries(i)%object_id) then
                ! Drop the damaged blob too, or republishing the same bytes
                ! would deduplicate onto it.
                call os_unlink(trim(target))
                call purge_damaged(store, entries)
                return
            end if
        end do
        if (stdout_at > 0) call os_cat(trim(work)//'/stdout', output_unit)
        if (stderr_at > 0) call os_cat(trim(work)//'/stderr', error_unit)
        hit = .true.
    end subroutine restore

    subroutine purge_damaged(store, entries)
        !! Delete every blob of an entry whose bytes no longer match its id.
        type(action_result_store_t), intent(in) :: store
        type(immutable_tree_entry_t), intent(in) :: entries(:)
        character(len=PATH_LEN) :: blob
        character(len=64) :: digest
        integer :: i, ierr

        do i = 1, size(entries)
            blob = immutable_store_blob_path(store%objects, entries(i)%object_id)
            call sha256_file(trim(blob), digest, ierr)
            if (ierr /= 0 .or. digest /= entries(i)%object_id) call os_unlink(trim(blob))
        end do
    end subroutine purge_damaged

    subroutine compile_and_store(store, key, compiler, inv, work, status)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: key, compiler, work
        type(invocation_t), intent(in) :: inv
        integer, intent(out) :: status
        character(len=PATH_LEN), allocatable :: argv(:), paths(:)
        type(immutable_tree_entry_t), allocatable :: entries(:)
        character(len=PATH_LEN) :: file, candidate
        character(len=64) :: result_id
        integer :: start, nl, ierr

        argv = [character(len=PATH_LEN) :: compiler, inv%args]
        if (inv%location_free) then
            ! Debug information records the folder of the compilation.
            argv = [argv, [character(len=PATH_LEN) :: &
                '-fdebug-prefix-map='//trim(inv%folder)//'=.']]
            ! Darwin's assembler writes its own line table.
            if (inv%debug .and. system_name() == 'macos') argv = [argv, &
                [character(len=PATH_LEN) :: '-Wa,-fdebug-compilation-dir=.']]
        end if
        status = os_run(argv, trim(work)//'/stdout', trim(work)//'/stderr', &
            'PWD', trim(inv%folder))
        call os_cat(trim(work)//'/stdout', output_unit)
        call os_cat(trim(work)//'/stderr', error_unit)
        if (status /= 0) return
        if (.not. os_is_file(inv%object)) return
        allocate (entries(0), paths(0))
        call add_entry('object', 'object.o', inv%object)
        call add_entry('stdout', 'stdout', trim(work)//'/stdout')
        call add_entry('stderr', 'stderr', trim(work)//'/stderr')
        start = 1
        do while (start <= len(inv%outputs))
            nl = index(inv%outputs(start:), achar(10))
            if (nl == 0) exit
            file = inv%outputs(start:start + nl - 2)
            start = start + nl
            candidate = join(inv%moddir, file)
            if (os_is_file(candidate)) call add_entry('module', trim(file), candidate)
        end do
        call action_result_publish_files(store, key, paths, entries, result_id, ierr)

    contains

        subroutine add_entry(role, name, path)
            character(len=*), intent(in) :: role, name, path
            type(immutable_tree_entry_t), allocatable :: grown(:)
            character(len=PATH_LEN), allocatable :: grown_paths(:)
            integer :: n

            n = size(entries)
            allocate (grown(n + 1), grown_paths(n + 1))
            grown(1:n) = entries
            grown_paths(1:n) = paths
            grown(n + 1)%role = role
            grown(n + 1)%path = name
            grown(n + 1)%mode = 420
            grown_paths(n + 1) = path
            call move_alloc(grown, entries)
            call move_alloc(grown_paths, paths)
        end subroutine add_entry

    end subroutine compile_and_store

    subroutine record(dir, event)
        character(len=*), intent(in) :: dir, event

        if (os_mkdir_p(trim(dir))) call os_append(trim(dir)//'/stats', event)
    end subroutine record

    subroutine print_stats()
        character(len=PATH_LEN) :: dir
        character(len=1) :: c
        integer :: unit, ios
        integer(int64) :: hits, misses, passes

        dir = cache_dir()
        hits = 0
        misses = 0
        passes = 0
        open (newunit=unit, file=trim(dir)//'/stats', access='stream', &
            form='unformatted', status='old', action='read', iostat=ios)
        if (ios == 0) then
            do
                read (unit, iostat=ios) c
                if (ios /= 0) exit
                select case (c)
                case ('h')
                    hits = hits + 1
                case ('m')
                    misses = misses + 1
                case ('p')
                    passes = passes + 1
                end select
            end do
            close (unit)
        end if
        write (*, '(a,a)') 'cache directory   ', trim(dir)
        write (*, '(a,i0)') 'hits              ', hits
        write (*, '(a,i0)') 'misses            ', misses
        write (*, '(a,i0)') 'not cacheable     ', passes
    end subroutine print_stats

    subroutine evict_now(status)
        integer, intent(out) :: status
        type(action_result_store_t) :: store
        type(action_result_evict_stats_t) :: stats
        logical :: ok
        integer :: ierr

        call open_store(cache_dir(), store, ok)
        status = 1
        if (.not. ok) return
        call action_result_evict(store, stats, ierr)
        write (*, '(a,i0,a,i0)') 'bytes before ', stats%bytes_before, &
            ', after ', stats%bytes_after
        status = merge(0, 1, ierr == 0)
    end subroutine evict_now

    integer(int64) function env_size(name, default) result(value)
        !! Integer with optional K, M, G or T suffix (powers of 1024).
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: default
        character(len=64) :: text
        integer(int64) :: scale
        integer :: ios, n

        value = default
        call get_environment_variable(name, text)
        n = len_trim(text)
        if (n == 0) return
        scale = 1
        select case (text(n:n))
        case ('K', 'k')
            scale = 1024_int64
        case ('M', 'm')
            scale = 1024_int64**2
        case ('G', 'g')
            scale = 1024_int64**3
        case ('T', 't')
            scale = 1024_int64**4
        end select
        if (scale > 1) n = n - 1
        read (text(1:n), *, iostat=ios) value
        if (ios /= 0) then
            value = default
            return
        end if
        value = value * scale
    end function env_size

    function basename(path) result(name)
        character(len=*), intent(in) :: path
        character(len=PATH_LEN) :: name

        name = path(index(path, '/', back=.true.) + 1:)
    end function basename

    function dirname(path) result(dir)
        character(len=*), intent(in) :: path
        character(len=PATH_LEN) :: dir
        integer :: slash

        slash = index(path, '/', back=.true.)
        dir = '.'
        if (slash > 1) dir = path(1:slash - 1)
        if (slash == 1) dir = '/'
    end function dirname

    function join(dir, file) result(path)
        character(len=*), intent(in) :: dir, file
        character(len=PATH_LEN) :: path

        if (len_trim(dir) == 0 .or. trim(dir) == '.') then
            path = file
        else
            path = trim(dir)//'/'//trim(file)
        end if
    end function join

end module fortcache_core
