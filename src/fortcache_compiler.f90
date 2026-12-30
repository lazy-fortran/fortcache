module fortcache_compiler
    !! What gfortran writes for the same command and sources depends on more
    !! than the command: the compiler itself, the header its driver adds, some
    !! variables of the environment, the processor, and the folder it runs in.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_program, only: job_t, program_result_t, program_run, &
        environment_copy, environment_set
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_read_all, file_write_all, folder_create, &
        system_processor
    use fortsched_cache_key, only: cache_digest, cache_file_digest
    implicit none
    private

    integer, parameter :: HASH_LEN = 64

    public :: location_free_compile, environment_key, compiler_environment_key, &
        native_cpu_flags, host_cpu_identity, host_cpu_key, driver_preinclude_key

contains

    pure logical function location_free_compile(flags, tokens, source_argument, &
            root) result(location_free)
        !! True when a gfortran compile run in root with these arguments gives
        !! the same result in any other root: nothing names the root, and no
        !! option records the working directory, writes an output the cache
        !! does not hold, or reads a file the key does not cover by content.
        !! flags are the blank-separated baseline and project flags, tokens
        !! the newline-separated module and include options fo generates.
        character(len=*), intent(in) :: flags, tokens, source_argument, root
        !! `--`: the long spellings, among them --include-directory=DIR.
        character(len=*), parameter :: bound(*) = [character(len=28) :: &
            '--', '-coverage', '-fprofile', '-ftest-coverage', &
            '-fpath-coverage', '-fcondition-coverage', &
            '-fbranch-probabilities', '-fauto-profile', '-flto', '-foffload', &
            '-gsplit-dwarf', '-fworking-directory', '-fdump', '-save-temps', &
            '-frecord-gcc-switches', '-fcallgraph-info', '-fstack-usage', &
            '-fsave-optimization-record', '-fopt-info', '-fdiagnostics-format', &
            '-fdiagnostics-add-output', '-fdiagnostics-set-output', &
            '-fcompare-debug', '-aux-info', '-d', &
            '-I', '-i', '-J', '-B', '-M', '-o', '-specs', &
            '-fplugin', '-fpre-include', '-fintrinsic-modules-path', &
            '-wrapper', '-Wp,', '-Wa,', '-Xpreprocessor', '-Xassembler']
        integer :: i, start, n, k, n_root

        location_free = .false.
        n_root = len_trim(root)
        if (n_root == 0) return
        ! The compiler is started with PWD=root, in fo's KEY=VALUE;... form.
        if (scan(root(:n_root), ';'//achar(10)) > 0) return
        if (index(tokens, root(:n_root)) > 0) return
        if (index(source_argument, root(:n_root)) > 0) return
        if (index(flags, root(:n_root)) > 0) return
        n = len_trim(flags)
        start = 0
        do i = 1, n + 1
            if (i <= n) then
                if (flags(i:i) /= ' ') then
                    if (start == 0) start = i
                    cycle
                end if
            end if
            if (start == 0) cycle
            ! A word that is no option is a file or an option's argument.
            if (flags(start:start) /= '-') return
            do k = 1, size(bound)
                if (index(flags(start:i - 1), trim(bound(k))) == 1) return
            end do
            start = 0
        end do
        location_free = .true.
    end function location_free_compile

    function environment_key(names) result(key)
        !! Digest of the set variables among names, blank when none is set.
        character(len=*), intent(in) :: names(:)
        character(len=:), allocatable :: key, text, value
        character(len=HASH_LEN) :: digest
        integer :: i, length, status

        text = ''
        do i = 1, size(names)
            call get_environment_variable(trim(names(i)), length=length, status=status)
            if (status /= 0 .or. length <= 0) cycle
            allocate (character(len=length) :: value)
            call get_environment_variable(trim(names(i)), value)
            text = text//trim(names(i))//'='//value//new_line('a')
            deallocate (value)
        end do
        key = ''
        if (len(text) == 0) return
        digest = sha256_string(text)
        key = digest
    end function environment_key

    function compiler_environment_key() result(key)
        !! Variables that change what gfortran writes for the same command:
        !! where the driver finds the compiler proper, and the deployment
        !! target on macOS.
        character(len=:), allocatable :: key

        key = environment_key([character(len=24) :: 'COMPILER_PATH', &
            'GCC_EXEC_PREFIX', 'MACOSX_DEPLOYMENT_TARGET'])
    end function compiler_environment_key

    pure logical function native_cpu_flags(flags) result(native)
        !! -march=native, -mtune=native or -mcpu=native: the object depends
        !! on the CPU of the compiling host.
        character(len=*), intent(in) :: flags

        native = index(flags, '=native') > 0
    end function native_cpu_flags

    function host_cpu_identity() result(identity)
        !! What `-march=native`/`-mtune=native` resolve from. Where the system
        !! does not tell, the identity is unique to this process, so such an
        !! action is never shared. Called only from serial code; memoized.
        character(len=:), allocatable :: identity
        character(len=:), allocatable, save :: known
        character(len=100) :: line
        type(status_t) :: status
        integer :: stamp(8)
        integer(int64) :: clock

        if (allocated(known)) then
            identity = known
            return
        end if
        call system_processor(identity, status)
        if (.not. status%ok()) then
            call date_and_time(values=stamp)
            call system_clock(clock)
            write (line, '(8i0,a,i0)') stamp, ':', clock
            identity = 'unknown:'//trim(line)
        end if
        known = identity
    end function host_cpu_identity

    function host_cpu_key() result(key)
        character(len=HASH_LEN) :: key

        key = sha256_string(host_cpu_identity())
    end function host_cpu_key

    subroutine driver_preinclude_key(command, driver_key, memo_dir, key)
        !! Path and content of the header the gfortran driver passes to the
        !! compiler proper with -fpre-include, blank when it passes none. On
        !! glibc systems it is /usr/include/finclude/math-vector-fortran.h,
        !! whose SIMD declarations decide whether loops call libmvec: the
        !! same driver compiles other objects on a host with another C
        !! library. command is the driver with its fixed arguments. It is asked
        !! once: memo_dir keeps the answer under driver_key, which names the
        !! content of the driver.
        type(string_list_t), intent(in) :: command
        character(len=*), intent(in) :: driver_key, memo_dir
        character(len=HASH_LEN), intent(out) :: key
        character(len=HASH_LEN) :: content
        character(len=512) :: parts(3)
        character(len=:), allocatable :: path, memo
        type(status_t) :: status

        key = ''
        memo = trim(memo_dir)//'/preinclude-'//trim(driver_key)
        call file_read_all(memo, path, status)
        if (status%ok()) status%code = merge(0, 1, len(path) > 0)
        if (.not. status%ok()) then
            call ask_driver(command, path, status)
            if (.not. status%ok()) return
            if (len(path) == 0) path = '-'
            call folder_create(trim(memo_dir), status, parents=.true.)
            if (status%ok()) call file_write_all(memo, path//new_line('a'), status)
        end if
        if (index(path, new_line('a')) > 0) path = path(:index(path, new_line('a')) - 1)
        if (path == '-') return
        call cache_file_digest(path, content)
        parts(1) = 'driver-pre-include'
        parts(2) = path
        parts(3) = content
        key = cache_digest(parts, size(parts))
    end subroutine driver_preinclude_key

    subroutine ask_driver(command, path, status)
        !! The last -fpre-include option in the command of the compiler proper.
        type(string_list_t), intent(in) :: command
        character(len=:), allocatable, intent(out) :: path
        type(status_t), intent(out) :: status
        character(len=*), parameter :: option = '-fpre-include='
        character(len=*), parameter :: arguments(*) = [character(len=9) :: &
            '-###', '-x', 'f95', '-c', '/dev/null', '-o', '/dev/null']
        type(job_t) :: job
        type(program_result_t) :: result
        type(string_list_t) :: environment
        character(len=:), allocatable :: line
        integer :: i, start, finish

        path = ''
        job%program = command%items(1)%s
        do i = 2, command%n
            call job%arguments%push(command%items(i)%s)
        end do
        do i = 1, size(arguments)
            call job%arguments%push(trim(arguments(i)))
        end do
        call environment_copy(environment)
        call environment_set(environment, 'LC_ALL', 'C')
        job%environment = environment
        call program_run(job, result, status, error=line, limit=30000000000_int64)
        if (.not. status%ok()) return
        if (result%exit_code /= 0) then
            status%code = 1
            return
        end if
        start = index(line, 'f951')
        if (start == 0) return
        line = line(start:)
        if (index(line, new_line('a')) > 0) line = line(:index(line, new_line('a')) - 1)
        start = index(line, option, back=.true.)
        if (start == 0) return
        start = start + len(option)
        finish = scan(line(start:), '"'' ')
        if (finish == 0) finish = len(line) - start + 2
        path = line(start:start + finish - 2)
    end subroutine ask_driver

end module fortcache_compiler
