!> Text helpers for peppermill: numbers, names of bodies and frames, and
!> epochs as text in the time system the user picked.
module peppermill_text

    use pepper_module, only: pepper_context, wp, ip
    implicit none
    private

    !> How epochs are shown.
    integer, parameter, public :: time_utc = 1       !! UTC calendar (needs a leapseconds kernel)
    integer, parameter, public :: time_tdb = 2       !! TDB calendar
    integer, parameter, public :: time_et = 3        !! ET: TDB seconds past J2000
    integer, parameter, public :: time_jd = 4        !! Julian date (TDB)

    real(wp), parameter, public :: spd = 86400.0_wp   !! seconds per day
    real(wp), parameter, public :: j2000_jd = 2451545.0_wp  !! Julian date of J2000

    public :: itoa, rtoa, etoa, lower, basename, human_bytes
    public :: body_name, frame_name, class_frame_name
    public :: time_string, duration_string, html_escape

contains

    !> An integer as text.
    pure function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=24) :: buf
        write (buf, '(I0)') i
        s = trim(buf)
    end function itoa

    !> A real as text, with `fmt` (default: a general format).
    function rtoa(x, fmt) result(s)
        real(wp), intent(in) :: x
        character(len=*), intent(in), optional :: fmt
        character(len=:), allocatable :: s
        character(len=64) :: buf
        if (present(fmt)) then
            write (buf, fmt) x
        else
            write (buf, '(G0.10)') x
        end if
        s = trim(adjustl(buf))
        if (len(s) > 0) then                 ! F0.d leaves out the zero before the point
            if (s(1:1) == '.') s = '0'//s
        end if
        if (len(s) > 1) then
            if (s(1:2) == '-.') s = '-0'//s(2:)
        end if
    end function rtoa

    !> A real in exponential notation with `digits` significant digits.
    function etoa(x, digits) result(s)
        real(wp), intent(in) :: x
        integer, intent(in) :: digits
        character(len=:), allocatable :: s
        character(len=64) :: buf
        character(len=16) :: fmt
        write (fmt, '(A,I0,A,I0,A)') '(ES', digits + 8, '.', digits - 1, 'E2)'
        write (buf, fmt) x
        s = trim(adjustl(buf))
    end function etoa

    !> `s` in lower case.
    pure function lower(s) result(l)
        character(len=*), intent(in) :: s
        character(len=len(s)) :: l
        integer :: i
        l = s
        do i = 1, len(s)
            if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') l(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function lower

    !> The file name of a path, without its folder.
    pure function basename(path) result(name)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name
        integer :: k
        k = max(index(path, '/', back=.true.), index(path, '\', back=.true.))
        name = path(k + 1:)
    end function basename

    !> A size in bytes as text ('12.3 MB').
    function human_bytes(n) result(s)
        use iso_fortran_env, only: int64
        integer(int64), intent(in) :: n
        character(len=:), allocatable :: s
        real(wp) :: x
        x = real(n, wp)
        if (x < 1024.0_wp) then
            s = itoa(int(n))//' bytes'
        else if (x < 1024.0_wp**2) then
            s = rtoa(x/1024.0_wp, '(F0.1)')//' KB'
        else if (x < 1024.0_wp**3) then
            s = rtoa(x/1024.0_wp**2, '(F0.1)')//' MB'
        else
            s = rtoa(x/1024.0_wp**3, '(F0.2)')//' GB'
        end if
    end function human_bytes

    !> The name of body `code` (built-in or from loaded kernels), or the code.
    function body_name(ctx, code) result(s)
        type(pepper_context), intent(inout) :: ctx
        integer, intent(in) :: code
        character(len=:), allocatable :: s
        character(len=36) :: name
        logical :: found
        call ctx%bodc2n(int(code, ip), name, found)
        if (ctx%failed()) then
            call ctx%reset()
            found = .false.
        end if
        if (found) then
            s = trim(name)
        else
            s = itoa(code)
        end if
    end function body_name

    !> The name of frame `code`, or the code.
    function frame_name(ctx, code) result(s)
        type(pepper_context), intent(inout) :: ctx
        integer, intent(in) :: code
        character(len=:), allocatable :: s
        character(len=32) :: name
        call ctx%frmnam(int(code, ip), name)
        if (ctx%failed()) then
            call ctx%reset()
            name = ''
        end if
        if (len_trim(name) > 0) then
            s = trim(name)
        else
            s = itoa(code)
        end if
    end function frame_name

    !> The name of the PCK frame (class 2) with class ID `clssid`, or the ID.
    function class_frame_name(ctx, clssid) result(s)
        type(pepper_context), intent(inout) :: ctx
        integer, intent(in) :: clssid
        character(len=:), allocatable :: s
        character(len=32) :: name
        integer(ip) :: frcode, cent
        logical :: found
        call ctx%ccifrm(2_ip, int(clssid, ip), frcode, name, cent, found)
        if (ctx%failed()) then
            call ctx%reset()
            found = .false.
        end if
        if (found) then
            s = trim(name)
        else
            s = itoa(clssid)
        end if
    end function class_frame_name

    !> Epoch `et` (TDB seconds past J2000) as text in time system `mode`.
    !> UTC needs a leapseconds kernel: without one the epoch is shown in TDB.
    function time_string(ctx, et, mode) result(s)
        type(pepper_context), intent(inout) :: ctx
        real(wp), intent(in) :: et
        integer, intent(in) :: mode
        character(len=:), allocatable :: s
        character(len=64) :: buf
        select case (mode)
        case (time_utc)
            call ctx%et2utc(et, 'ISOC', 3_ip, buf)
            if (.not. ctx%failed()) then
                s = iso_space(buf)//' UTC'
                return
            end if
            call ctx%reset()
            s = tdb_calendar(ctx, et)
        case (time_et)
            s = rtoa(et, '(F0.3)')
        case (time_jd)
            s = 'JD '//rtoa(j2000_jd + et/spd, '(F0.6)')
        case default
            s = tdb_calendar(ctx, et)
        end select
    end function time_string

    !> Epoch as a TDB calendar date, 'YYYY-MM-DD HH:MM:SS.sss TDB' (no kernels needed).
    function tdb_calendar(ctx, et) result(s)
        type(pepper_context), intent(inout) :: ctx
        real(wp), intent(in) :: et
        character(len=:), allocatable :: s
        character(len=64) :: buf
        call ctx%timout(et, 'YYYY-MM-DD HR:MN:SC.### ::TDB', buf)
        if (ctx%failed()) then
            call ctx%reset()
            call ctx%etcal(et, buf)
            if (ctx%failed()) then
                call ctx%reset()
                buf = rtoa(et, '(F0.3)')
            else
                buf = iso_from_etcal(buf)
            end if
        end if
        s = trim(buf)//' TDB'
    end function tdb_calendar

    !> ETCAL's 'YYYY MON DD HR:MN:SC.sss' as 'YYYY-MM-DD HR:MN:SC.sss'
    !> (dates with an era, B.C. or A.D., are kept as they are).
    function iso_from_etcal(cal) result(s)
        character(len=*), intent(in) :: cal
        character(len=:), allocatable :: s
        character(len=3), parameter :: months(12) = ['JAN', 'FEB', 'MAR', 'APR', 'MAY', 'JUN', &
                                                     'JUL', 'AUG', 'SEP', 'OCT', 'NOV', 'DEC']
        character(len=16) :: year, mon, day, time
        character(len=2) :: mm
        integer :: ios, m
        s = trim(adjustl(cal))
        if (index(s, '.C.') > 0 .or. index(s, '.D.') > 0) return
        read (s, *, iostat=ios) year, mon, day, time
        if (ios /= 0) return
        m = findloc(months, mon(1:3), dim=1)
        if (m == 0) return
        write (mm, '(I2.2)') m
        s = trim(year)//'-'//mm//'-'//trim(day)//' '//trim(time)
    end function iso_from_etcal

    !> An ISO time with the 'T' replaced by a blank.
    function iso_space(iso) result(s)
        character(len=*), intent(in) :: iso
        character(len=:), allocatable :: s
        integer :: k
        s = trim(adjustl(iso))
        k = index(s, 'T')
        if (k > 0) s(k:k) = ' '
    end function iso_space

    !> A duration in seconds as text, in the most readable unit.
    function duration_string(dt) result(s)
        real(wp), intent(in) :: dt
        character(len=:), allocatable :: s
        real(wp) :: a
        a = abs(dt)
        if (a < 120.0_wp) then
            s = rtoa(dt, '(F0.3)')//' s'
        else if (a < 2.0_wp*3600.0_wp) then
            s = rtoa(dt/60.0_wp, '(F0.2)')//' min'
        else if (a < 2.0_wp*spd) then
            s = rtoa(dt/3600.0_wp, '(F0.2)')//' h'
        else if (a < 3.0_wp*365.25_wp*spd) then
            s = rtoa(dt/spd, '(F0.2)')//' d'
        else
            s = rtoa(dt/(365.25_wp*spd), '(F0.2)')//' yr'
        end if
    end function duration_string

    !> Text with &, < and > escaped, for HTML.
    function html_escape(text) result(s)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: s
        integer :: i
        s = ''
        do i = 1, len(text)
            select case (text(i:i))
            case ('&')
                s = s//'&amp;'
            case ('<')
                s = s//'&lt;'
            case ('>')
                s = s//'&gt;'
            case default
                s = s//text(i:i)
            end select
        end do
    end function html_escape

end module peppermill_text
