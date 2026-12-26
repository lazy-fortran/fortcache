module fortcache_scan
    !! Line scanner for the statements that decide a compilation's inputs and
    !! module outputs: use, module and submodule.
    use fortstd_status, only: status_t
    use fortstd_system, only: file_read_all
    implicit none
    private

    integer, parameter, public :: NAME_LEN = 256

    type, public :: scan_t
        character(len=NAME_LEN), allocatable :: uses(:)
        !! Module and submodule files this source writes (m.mod, m@s.smod).
        character(len=NAME_LEN), allocatable :: defines(:)
        !! Ancestor files a submodule reads (m.smod, m@p.smod).
        character(len=NAME_LEN), allocatable :: ancestors(:)
    end type scan_t

    public :: scan_init, scan_file, add_unique

contains

    subroutine scan_init(s)
        type(scan_t), intent(out) :: s

        allocate (s%uses(0), s%defines(0), s%ancestors(0))
    end subroutine scan_init

    subroutine scan_file(path, fixed_form, s, ok)
        !! Every statement on its own: continued lines are joined, lines with
        !! several statements are split, comments are dropped.
        character(len=*), intent(in) :: path
        logical, intent(in) :: fixed_form
        type(scan_t), intent(inout) :: s
        logical, intent(out) :: ok
        character(len=:), allocatable :: text, line, statement
        character(len=1) :: quote
        type(status_t) :: status
        integer :: start, finish, first
        logical :: continued

        call file_read_all(trim(path), text, status)
        ok = status%ok()
        if (.not. ok) return
        statement = ''
        quote = ' '
        continued = .false.
        start = 1
        do while (start <= len(text))
            finish = index(text(start:), achar(10))
            finish = merge(len(text), start + finish - 2, finish == 0)
            line = text(start:finish)
            start = finish + 2
            if (len(line) > 0) then
                if (line(len(line):) == achar(13)) line = line(:len(line) - 1)
            end if
            if (len_trim(line) == 0) cycle
            if (line(1:1) == '#') cycle
            call uncomment_openmp(line)
            if (fixed_form) then
                if (scan(line(1:1), 'cC*!') > 0) cycle
                ! A tab ends the label field like column 6.
                continued = .false.
                if (len(line) >= 6 .and. index(line(:min(6, len(line))), achar(9)) == 0) &
                    continued = line(6:6) /= ' ' .and. line(6:6) /= '0'
                if (continued) then
                    line = line(7:)
                else
                    call end_statement()
                end if
            else if (continued) then
                first = verify(line, ' '//achar(9))
                if (line(first:first) == '!') cycle
                if (line(first:first) == '&') line = line(first + 1:)
            end if
            call add_statements(line)
            if (.not. fixed_form) then
                continued = .false.
                if (len_trim(statement) > 0) continued = &
                    statement(len_trim(statement):len_trim(statement)) == '&'
                if (continued) then
                    statement = statement(:len_trim(statement) - 1)
                else
                    call end_statement()
                end if
            end if
        end do
        call end_statement()

    contains

        subroutine add_statements(part)
            character(len=*), intent(in) :: part
            integer :: i, from

            from = 1
            do i = 1, len(part)
                if (quote /= ' ') then
                    if (part(i:i) == quote) quote = ' '
                else if (part(i:i) == '"' .or. part(i:i) == "'") then
                    quote = part(i:i)
                else if (part(i:i) == '!') then
                    statement = statement//part(from:i - 1)
                    return
                else if (part(i:i) == ';') then
                    statement = statement//part(from:i - 1)
                    call end_statement()
                    from = i + 1
                end if
            end do
            statement = statement//part(from:)
        end subroutine add_statements

        subroutine end_statement()
            if (len_trim(statement) > 0) call scan_line(statement, s)
            statement = ''
            quote = ' '
        end subroutine end_statement

    end subroutine scan_file

    subroutine uncomment_openmp(line)
        !! With OpenMP a line after the sentinel `!$` is code. Without it the
        !! key only covers one more file.
        character(len=*), intent(inout) :: line
        integer :: first

        first = verify(line, ' '//achar(9))
        if (first == 0 .or. first + 2 > len(line)) return
        if (line(first:first + 1) /= '!$' .and. .not. (first == 1 .and. &
            (line(1:2) == 'c$' .or. line(1:2) == 'C$' .or. line(1:2) == '*$'))) return
        if (scan(line(first + 2:first + 2), ' &'//achar(9)) > 0) &
            line(first:first + 1) = '  '
    end subroutine uncomment_openmp

    subroutine scan_line(raw, s)
        character(len=*), intent(in) :: raw
        type(scan_t), intent(inout) :: s
        character(len=len(raw) + 16) :: line, low
        character(len=NAME_LEN) :: name, parent, root
        integer :: p, q, colon

        line = raw
        do p = 1, len(line)
            if (line(p:p) == achar(9)) line(p:p) = ' '
        end do
        line = adjustl(line)
        low = lower(line)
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

end module fortcache_scan
