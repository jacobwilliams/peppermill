!> Axis ticks for peppermill's plots: "nice" numbers for value axes, and
!> calendar-aligned ticks (years, months, days, hours, ...) for time axes.
!>
!> Calendar dates here are on the TDB time scale, computed from ET directly
!> (proleptic Gregorian calendar), so no kernels are needed.
module peppermill_axes

    use pepper_module, only: wp
    implicit none
    private

    real(wp), parameter :: spd = 86400.0_wp

    public :: nice_ticks, time_ticks, civil_to_et, et_to_civil

contains

    !> Days from 1970-01-01 to y-m-d (Gregorian; H. Hinnant's algorithm).
    pure integer function days_from_civil(y, m, d) result(n)
        integer, intent(in) :: y, m, d
        integer :: yy, era, yoe, doy, doe
        yy = y
        if (m <= 2) yy = y - 1
        era = merge(yy, yy - 399, yy >= 0)/400
        yoe = yy - era*400
        doy = (153*(m + merge(-3, 9, m > 2)) + 2)/5 + d - 1
        doe = yoe*365 + yoe/4 - yoe/100 + doy
        n = era*146097 + doe - 719468
    end function days_from_civil

    !> The date of day `n` from 1970-01-01.
    pure subroutine civil_from_days(n, y, m, d)
        integer, intent(in) :: n
        integer, intent(out) :: y, m, d
        integer :: z, era, doe, yoe, doy, mp
        z = n + 719468
        era = merge(z, z - 146096, z >= 0)/146097
        doe = z - era*146097
        yoe = (doe - doe/1460 + doe/36524 - doe/146096)/365
        y = yoe + era*400
        doy = doe - (365*yoe + yoe/4 - yoe/100)
        mp = (5*doy + 2)/153
        d = doy - (153*mp + 2)/5 + 1
        m = mp + merge(3, -9, mp < 10)
        if (m <= 2) y = y + 1
    end subroutine civil_from_days

    !> ET of 00:00 TDB on y-m-d.
    pure real(wp) function civil_to_et(y, m, d) result(et)
        integer, intent(in) :: y, m, d
        et = real(days_from_civil(y, m, d) - days_from_civil(2000, 1, 1), wp)*spd - 0.5_wp*spd
    end function civil_to_et

    !> The TDB calendar date and seconds of day of `et`.
    pure subroutine et_to_civil(et, y, m, d, sod)
        real(wp), intent(in) :: et
        integer, intent(out) :: y, m, d
        real(wp), intent(out) :: sod
        real(wp) :: days
        integer :: n
        days = (et + 0.5_wp*spd)/spd
        n = floor(days)
        sod = (days - n)*spd
        call civil_from_days(n + days_from_civil(2000, 1, 1), y, m, d)
    end subroutine et_to_civil

    !> At most about `nmax` round values (1, 2 or 5 times a power of ten)
    !> covering [a, b].
    subroutine nice_ticks(a, b, nmax, ticks, step)
        real(wp), intent(in) :: a, b
        integer, intent(in) :: nmax
        real(wp), allocatable, intent(out) :: ticks(:)
        real(wp), intent(out) :: step
        real(wp) :: raw, mag, f, first
        integer :: n, i
        if (.not. (b > a)) then
            allocate (ticks(0))
            step = 1.0_wp
            return
        end if
        raw = (b - a)/max(1, nmax)
        mag = 10.0_wp**floor(log10(raw))
        f = raw/mag
        if (f <= 1.0_wp) then
            step = mag
        else if (f <= 2.0_wp) then
            step = 2.0_wp*mag
        else if (f <= 5.0_wp) then
            step = 5.0_wp*mag
        else
            step = 10.0_wp*mag
        end if
        first = ceiling(a/step - 1.0e-9_wp)*step
        n = max(0, floor((b - first)/step + 1.0e-9_wp) + 1)
        allocate (ticks(n))
        do i = 1, n
            ticks(i) = first + (i - 1)*step
            if (abs(ticks(i)) < 1.0e-12_wp*step) ticks(i) = 0.0_wp
        end do
    end subroutine nice_ticks

    !> Ticks for a time axis over ET [t0, t1], at most about `nmax`, at
    !> calendar boundaries (TDB), with their labels.
    subroutine time_ticks(t0, t1, nmax, ticks, labels)
        real(wp), intent(in) :: t0, t1
        integer, intent(in) :: nmax
        real(wp), allocatable, intent(out) :: ticks(:)
        character(len=20), allocatable, intent(out) :: labels(:)
        integer, parameter :: year_steps(*) = [1, 2, 5, 10, 20, 50, 100, 200, 500, 1000, 2000, 5000]
        integer, parameter :: month_steps(*) = [1, 2, 3, 6]
        real(wp), parameter :: sec_steps(*) = [1.0_wp, 2.0_wp, 5.0_wp, 10.0_wp, 15.0_wp, 30.0_wp, &
                                               60.0_wp, 120.0_wp, 300.0_wp, 600.0_wp, 900.0_wp, 1800.0_wp, &
                                               3600.0_wp, 7200.0_wp, 10800.0_wp, 21600.0_wp, 43200.0_wp, &
                                               spd, 2*spd, 5*spd, 10*spd, 15*spd]
        real(wp) :: span, step, t, sod
        integer :: i, y0, y1, m, d, ystep, mstep, n, y, k, mm
        real(wp), allocatable :: tt(:)
        character(len=20), allocatable :: ll(:)

        allocate (tt(0), ll(0))
        span = t1 - t0
        if (.not. (span > 0.0_wp)) then
            call move_alloc(tt, ticks)
            call move_alloc(ll, labels)
            return
        end if
        call et_to_civil(t0, y0, m, d, sod)
        call et_to_civil(t1, y1, m, d, sod)

        if (span > 2.5_wp*365.25_wp*spd) then             ! years
            ystep = year_steps(size(year_steps))
            do i = 1, size(year_steps)
                if (span/(year_steps(i)*365.25_wp*spd) <= nmax) then
                    ystep = year_steps(i)
                    exit
                end if
            end do
            y = y0 - modulo(y0, ystep)
            do while (y <= y1 + ystep)
                t = civil_to_et(y, 1, 1)
                if (t >= t0 .and. t <= t1) call push(t, label_year(y))
                y = y + ystep
            end do
        else if (span > 75.0_wp*spd) then                    ! months
            mstep = month_steps(size(month_steps))
            do i = 1, size(month_steps)
                if (span/(month_steps(i)*30.44_wp*spd) <= nmax) then
                    mstep = month_steps(i)
                    exit
                end if
            end do
            do y = y0, y1
                do mm = 1, 12, mstep
                    t = civil_to_et(y, mm, 1)
                    if (t >= t0 .and. t <= t1) call push(t, label_month(y, mm))
                end do
            end do
        else                                                   ! fixed steps from midnight
            step = sec_steps(size(sec_steps))
            do i = 1, size(sec_steps)
                if (span/sec_steps(i) <= nmax) then
                    step = sec_steps(i)
                    exit
                end if
            end do
            ! ticks at multiples of the step from 00:00 TDB of 2000-01-01
            k = ceiling((t0 + 0.5_wp*spd)/step - 1.0e-9_wp)
            n = 0
            do
                t = k*step - 0.5_wp*spd
                if (t > t1 .or. n > 4*nmax + 10) exit
                call push(t, label_time(t, step))
                k = k + 1
                n = n + 1
            end do
        end if
        call move_alloc(tt, ticks)
        call move_alloc(ll, labels)

    contains

        subroutine push(t, label)
            real(wp), intent(in) :: t
            character(len=*), intent(in) :: label
            character(len=20) :: l
            l = label
            tt = [tt, t]
            ll = [ll, l]
        end subroutine push

        function label_year(y) result(s)
            integer, intent(in) :: y
            character(len=20) :: s
            write (s, '(I0)') y
        end function label_year

        function label_month(y, m) result(s)
            integer, intent(in) :: y, m
            character(len=20) :: s
            write (s, '(I0,"-",I2.2)') y, m
        end function label_month

        function label_time(t, step) result(s)
            real(wp), intent(in) :: t, step
            character(len=20) :: s
            integer :: yy, mo, dd, hh, mi, ss
            real(wp) :: sec
            call et_to_civil(t + 1.0e-6_wp, yy, mo, dd, sec)
            hh = int(sec/3600.0_wp)
            mi = int((sec - hh*3600.0_wp)/60.0_wp)
            ss = int(sec - hh*3600.0_wp - mi*60.0_wp)
            if (step >= spd) then
                write (s, '(I0,"-",I2.2,"-",I2.2)') yy, mo, dd
            else if (step >= 60.0_wp) then
                if (hh == 0 .and. mi == 0) then
                    write (s, '(I2.2,"-",I2.2)') mo, dd
                else
                    write (s, '(I2.2,":",I2.2)') hh, mi
                end if
            else
                write (s, '(I2.2,":",I2.2,":",I2.2)') hh, mi, ss
            end if
        end function label_time

    end subroutine time_ticks

end module peppermill_axes
