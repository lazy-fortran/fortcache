program fortcache
    !! Compiler cache for Fortran: see PLAN.md.
    use fortcache_core, only: fortcache_main
    use fortcache_os, only: PATH_LEN
    implicit none
    character(len=PATH_LEN) :: argv0
    character(len=PATH_LEN), allocatable :: args(:)
    integer :: i, n, status

    call get_command_argument(0, argv0)
    n = command_argument_count()
    allocate (args(n))
    do i = 1, n
        call get_command_argument(i, args(i))
    end do
    call fortcache_main(argv0, args, status)
    call exit(status)
end program fortcache
