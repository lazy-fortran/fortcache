module fortcache_args
    !! gfortran argument model: decides whether an invocation is a cacheable
    !! single-source compilation and normalises the arguments for the key.
    use fortcache_os, only: PATH_LEN
    implicit none
    private

    type, public :: invocation_t
        character(len=PATH_LEN), allocatable :: args(:)
        logical :: cacheable = .false.
        character(len=:), allocatable :: reason
        character(len=PATH_LEN) :: source = ''
        character(len=PATH_LEN) :: object = ''
        character(len=PATH_LEN) :: moddir = '.'
        character(len=PATH_LEN), allocatable :: incdirs(:)
        logical :: preprocess = .false.
        logical :: fixed_form = .false.
        logical :: debug = .false.
        character(len=:), allocatable :: key_args
        !! The arguments without source, object and directories, by blanks,
        !! and those with a directory, by line feeds.
        character(len=:), allocatable :: flags, tokens
        !! The result is the same in every folder. Set with the key, together
        !! with the folder.
        logical :: location_free = .false.
        character(len=PATH_LEN) :: folder = ''
        !! Module files this source writes, one per line, set with the key.
        character(len=:), allocatable :: outputs
        !! Arguments for a preprocessing run (-E) of the same source.
        character(len=PATH_LEN), allocatable :: pp_args(:)
    end type invocation_t

    public :: parse_invocation, fortran_suffix

contains

    logical function fortran_suffix(path, upper, fixed)
        character(len=*), intent(in) :: path
        logical, intent(out) :: upper, fixed
        integer :: dot
        character(len=8) :: ext

        fortran_suffix = .false.
        upper = .false.
        fixed = .false.
        dot = index(path, '.', back=.true.)
        if (dot == 0 .or. dot < index(path, '/', back=.true.)) return
        ext = path(dot + 1:)
        select case (trim(ext))
        case ('f90', 'f95', 'f03', 'f08', 'f18')
            fortran_suffix = .true.
        case ('F90', 'F95', 'F03', 'F08', 'F18')
            fortran_suffix = .true.
            upper = .true.
        case ('f', 'for', 'ftn', 'f77')
            fortran_suffix = .true.
            fixed = .true.
        case ('F', 'FOR', 'FTN', 'F77', 'fpp', 'FPP')
            fortran_suffix = .true.
            upper = .true.
            fixed = trim(ext) /= 'fpp' .and. trim(ext) /= 'FPP'
        end select
    end function fortran_suffix

    subroutine parse_invocation(args, inv)
        character(len=*), intent(in) :: args(:)
        type(invocation_t), intent(out) :: inv
        integer :: i, nsrc
        logical :: compile_only, upper, fixed, cpp_flag, nocpp, free_flag, fixed_flag
        character(len=PATH_LEN) :: a
        character(len=PATH_LEN), allocatable :: pp(:)

        allocate (inv%args(size(args)), inv%incdirs(0), pp(0))
        inv%args = args
        inv%key_args = ''
        inv%flags = ''
        inv%tokens = ''
        inv%outputs = ''
        inv%reason = ''
        nsrc = 0
        compile_only = .false.
        cpp_flag = .false.
        nocpp = .false.
        free_flag = .false.
        fixed_flag = .false.
        upper = .false.
        fixed = .false.
        i = 0
        do while (i < size(args))
            i = i + 1
            a = args(i)
            if (unsupported(a)) then
                inv%reason = 'unsupported option '//trim(a)
                return
            end if
            select case (trim(a))
            case ('-c')
                compile_only = .true.
                call add_key('-c')
                cycle
            case ('-o')
                if (i == size(args)) return
                i = i + 1
                inv%object = args(i)
                if (trim(inv%object) == '-') then
                    inv%reason = 'output to standard output'
                    return
                end if
                cycle
            case ('-J')
                if (i == size(args)) return
                i = i + 1
                inv%moddir = args(i)
                call add_directory('-J', args(i))
                call add_key('-J')
                cycle
            case ('-I')
                if (i == size(args)) return
                i = i + 1
                call push(inv%incdirs, args(i))
                call add_directory('-I', args(i))
                call add_key('-I'//trim(args(i)))
                call push(pp, '-I'//trim(args(i)))
                cycle
            case ('-cpp')
                cpp_flag = .true.
            case ('-nocpp')
                nocpp = .true.
            case ('-ffree-form')
                free_flag = .true.
            case ('-ffixed-form')
                fixed_flag = .true.
            end select
            if (a(1:2) == '-o') then
                inv%object = a(3:)
                cycle
            end if
            if (a(1:2) == '-J') then
                inv%moddir = a(3:)
                call add_directory('-J', a(3:))
                call add_key('-J')
                cycle
            end if
            if (a(1:2) == '-I') then
                call push(inv%incdirs, a(3:))
                call add_directory('-I', a(3:))
                call add_key(a)
                call push(pp, a)
                cycle
            end if
            if (a(1:2) == '-g' .and. trim(a) /= '-g0') inv%debug = .true.
            if (a(1:1) /= '-' .and. len_trim(a) > 0) then
                if (.not. fortran_suffix(a, upper, fixed)) then
                    inv%reason = 'non-Fortran input '//trim(a)
                    return
                end if
                nsrc = nsrc + 1
                inv%source = a
                call add_key('<source>')
                call push(pp, a)
                cycle
            end if
            call add_key(a)
            call push(pp, a)
            inv%flags = inv%flags//' '//trim(a)
        end do
        if (.not. compile_only) then
            inv%reason = 'not a compilation (-c)'
            return
        end if
        if (nsrc /= 1) then
            inv%reason = 'not exactly one source'
            return
        end if
        inv%preprocess = (upper .or. cpp_flag) .and. .not. nocpp
        inv%fixed_form = (fixed .or. fixed_flag) .and. .not. free_flag
        if (len_trim(inv%object) == 0) inv%object = default_object(inv%source)
        if (len_trim(inv%moddir) == 0) inv%moddir = '.'
        call move_alloc(pp, inv%pp_args)
        inv%cacheable = .true.

    contains

        subroutine add_directory(option, directory)
            character(len=*), intent(in) :: option, directory

            inv%tokens = inv%tokens//option//trim(directory)//achar(10)
        end subroutine add_directory

        subroutine add_key(text)
            character(len=*), intent(in) :: text

            inv%key_args = inv%key_args//trim(text)//achar(10)
        end subroutine add_key

    end subroutine parse_invocation

    logical function unsupported(a)
        !! Options with side outputs or non-object results are not cached.
        character(len=*), intent(in) :: a

        unsupported = .false.
        select case (trim(a))
        case ('-E', '-S', '-fsyntax-only', '-v', '--version', '-###', '-x', &
                '--coverage', '-fprofile-arcs', '-ftest-coverage', '-save-temps', &
                '-', '-fprofile-generate', '-flto-report')
            unsupported = .true.
        end select
        if (unsupported) return
        unsupported = a(1:1) == '@' .or. a(1:2) == '-M' .or. &
            a(1:7) == '-fdump-' .or. a(1:12) == '-save-temps=' .or. &
            a(1:18) == '-fprofile-generate' .or. a(1:13) == '-fprofile-dir' .or. &
            a(1:2) == '-x'
    end function unsupported

    function default_object(source) result(object)
        character(len=*), intent(in) :: source
        character(len=PATH_LEN) :: object
        integer :: slash, dot

        slash = index(source, '/', back=.true.)
        dot = index(source, '.', back=.true.)
        object = source(slash + 1:dot - 1)//'.o'
    end function default_object

    subroutine push(list, item)
        character(len=PATH_LEN), allocatable, intent(inout) :: list(:)
        character(len=*), intent(in) :: item
        character(len=PATH_LEN), allocatable :: grown(:)

        allocate (grown(size(list) + 1))
        grown(1:size(list)) = list
        grown(size(list) + 1) = item
        call move_alloc(grown, list)
    end subroutine push

end module fortcache_args
