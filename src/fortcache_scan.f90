module fortcache_scan
    !! Line scanner for the statements that decide a compilation's inputs and
    !! module outputs: use, module, submodule and include.
    use fortcache_os, only: PATH_LEN
    implicit none
    private

    integer, parameter, public :: NAME_LEN = 256

    type, public :: scan_t
        character(len=NAME_LEN), allocatable :: uses(:)
        !! Module and submodule files this source writes (m.mod, m@s.smod).
        character(len=NAME_LEN), allocatable :: defines(:)
        !! Ancestor files a submodule reads (m.smod, m@p.smod).
        character(len=NAME_LEN), allocatable :: ancestors(:)
        character(len=PATH_LEN), allocatable :: includes(:)
    end type scan_t

    public :: scan_init, scan_file, add_unique

contains

    subroutine scan_init(s)
        type(scan_t), intent(out) :: s

        allocate (s%uses(0), s%defines(0), s%ancestors(0), s%includes(0))
    end subroutine scan_init

    subroutine scan_file(path, fixed_form, s, ok)
        character(len=*), intent(in) :: path
        logical, intent(in) :: fixed_form
        type(scan_t), intent(inout) :: s
        logical, intent(out) :: ok
        integer :: unit, ios
        character(len=8192) :: line

        open (newunit=unit, file=trim(path), status='old', action='read', &
            iostat=ios)
        ok = ios == 0
        if (.not. ok) return
        do
            read (unit, '(a)', iostat=ios) line
            if (ios /= 0) exit
            if (fixed_form) then
                if (scan(line(1:1), 'cC*!') > 0) cycle
            end if
            call scan_line(line, s)
        end do
        close (unit)
    end subroutine scan_file

    subroutine scan_line(raw, s)
        character(len=*), intent(in) :: raw
        type(scan_t), intent(inout) :: s
        character(len=len(raw)) :: line, low
        character(len=NAME_LEN) :: name, parent, root
        integer :: p, q, colon
        character(len=1) :: quote

        line = adjustl(raw)
        low = lower(line)
        p = index(low, '!')
        if (p > 0 .and. index(low(1:max(p - 1, 1)), "'") == 0 .and. &
            index(low(1:max(p - 1, 1)), '"') == 0) then
            low(p:) = ''
            line(p:) = ''
        end if
        if (starts_word(low, 'use')) then
            p = 4
            p = skip_blank(low, p)
            if (low(p:p) == ',') then
                q = index(low(p:), '::')
                if (q == 0) return
                p = p + q + 1
            else if (low(p:p + 1) == '::') then
                p = p + 2
            end if
            p = skip_blank(low, p)
            name = word(low, p)
            if (len_trim(name) > 0) call add_unique(s%uses, name)
        else if (starts_word(low, 'module')) then
            p = skip_blank(low, 7)
            name = word(low, p)
            q = p + len_trim(name)
            if (len_trim(name) > 0 .and. len_trim(low(q:)) == 0) &
                call add_unique(s%defines, trim(name)//'.mod')
        else if (starts_word(low, 'submodule')) then
            p = index(low, '(')
            q = index(low, ')')
            if (p == 0 .or. q < p) return
            colon = index(low(p:q), ':')
            if (colon > 0) then
                root = adjustl(low(p + 1:p + colon - 2))
                parent = adjustl(low(p + colon:q - 1))
                call add_unique(s%ancestors, trim(root)//'@'//trim(parent)//'.smod')
            else
                root = adjustl(low(p + 1:q - 1))
                call add_unique(s%ancestors, trim(root)//'.smod')
            end if
            name = word(low, skip_blank(low, q + 1))
            if (len_trim(name) > 0) &
                call add_unique(s%defines, trim(root)//'@'//trim(name)//'.smod')
        else if (starts_word(low, 'include')) then
            p = skip_blank(low, 8)
            quote = line(p:p)
            if (quote /= "'" .and. quote /= '"') return
            q = index(line(p + 1:), quote)
            if (q <= 1) return
            call add_unique_path(s%includes, line(p + 1:p + q - 1))
        end if
    end subroutine scan_line

    logical function starts_word(low, kw)
        character(len=*), intent(in) :: low, kw
        integer :: n

        n = len(kw)
        starts_word = .false.
        if (len(low) <= n) return
        if (low(1:n) /= kw) return
        starts_word = scan(low(n + 1:n + 1), ' ,:("'//"'") > 0
    end function starts_word

    integer function skip_blank(text, start) result(p)
        character(len=*), intent(in) :: text
        integer, intent(in) :: start

        p = start
        do while (p < len(text))
            if (text(p:p) /= ' ' .and. text(p:p) /= achar(9)) exit
            p = p + 1
        end do
    end function skip_blank

    function word(text, start) result(w)
        character(len=*), intent(in) :: text
        integer, intent(in) :: start
        character(len=NAME_LEN) :: w
        integer :: q

        w = ''
        q = start
        do while (q <= len(text))
            if (verify(text(q:q), 'abcdefghijklmnopqrstuvwxyz0123456789_') /= 0) exit
            q = q + 1
        end do
        if (q > start) w = text(start:q - 1)
    end function word

    pure function lower(text) result(out)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: out
        integer :: i, c

        out = text
        do i = 1, len(text)
            c = iachar(text(i:i))
            if (c >= 65 .and. c <= 90) out(i:i) = achar(c + 32)
        end do
    end function lower

    subroutine add_unique(list, item)
        character(len=NAME_LEN), allocatable, intent(inout) :: list(:)
        character(len=*), intent(in) :: item
        character(len=NAME_LEN), allocatable :: grown(:)

        if (any(list == item)) return
        allocate (grown(size(list) + 1))
        grown(1:size(list)) = list
        grown(size(list) + 1) = item
        call move_alloc(grown, list)
    end subroutine add_unique

    subroutine add_unique_path(list, item)
        character(len=PATH_LEN), allocatable, intent(inout) :: list(:)
        character(len=*), intent(in) :: item
        character(len=PATH_LEN), allocatable :: grown(:)

        if (any(list == item)) return
        allocate (grown(size(list) + 1))
        grown(1:size(list)) = list
        grown(size(list) + 1) = item
        call move_alloc(grown, list)
    end subroutine add_unique_path

end module fortcache_scan
