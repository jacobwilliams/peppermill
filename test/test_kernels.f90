!> Tests of peppermill_kernels: an SPK written here with PEPPER is read back
!> (segments, coverage, details, sampled states). If the kernels of
!> `pixi run kernels` are in data/, they are checked too.
program test_kernels

    use pepper_module, only: pepper_instance, pepper_context, wp, ip
    use peppermill_kernels
    use peppermill_text
    implicit none

    type(pepper_instance), target :: spice
    type(pepper_context), pointer :: ctx
    integer :: nfail = 0
    character(len=8) :: none = 'NONE'

    ctx => spice%context()
    call ctx%errprt('SET', none)

    call test_written_spk()
    call test_text()
    call test_merge()
    call test_data_kernels()

    if (nfail > 0) then
        write (*, '(I0,A)') nfail, ' check(s) failed'
        error stop 1
    end if
    write (*, '(A)') 'all checks passed'

contains

    !> Equal to within 1e-9 (absolute).
    elemental logical function near(a, b)
        real(wp), intent(in) :: a, b
        near = abs(a - b) <= 1.0e-9_wp
    end function near

    subroutine check(cond, what)
        logical, intent(in) :: cond
        character(len=*), intent(in) :: what
        if (cond) then
            write (*, '(A)') '  ok    '//what
        else
            write (*, '(A)') '  FAIL  '//what
            nfail = nfail + 1
        end if
    end subroutine check

    !> Write an SPK with two type 9 segments of a circular orbit, read it back.
    subroutine test_written_spk()
        character(len=*), parameter :: file = 'build/test_peppermill.bsp'
        integer, parameter :: n = 101
        real(wp), parameter :: r = 7000.0_wp, w = 1.0e-3_wp
        real(wp) :: epochs(n), states(6, n)
        real(wp), allocatable :: t(:), x(:, :), ua(:), ub(:)
        integer(ip) :: handle
        integer :: i, nu
        type(kernel_t) :: k
        character(len=:), allocatable :: msg, details
        logical :: ok, exists

        write (*, '(A)') 'written SPK'
        inquire (file=file, exist=exists)
        if (exists) then
            open (newunit=i, file=file)
            close (i, status='delete')
        end if
        do i = 1, n
            epochs(i) = 100.0_wp*(i - 1)
            states(:, i) = [r*cos(w*epochs(i)), r*sin(w*epochs(i)), 0.0_wp, &
                            -r*w*sin(w*epochs(i)), r*w*cos(w*epochs(i)), 0.0_wp]
        end do
        call ctx%spkopn(file, 'peppermill test', 0_ip, handle)
        call ctx%spkw09(handle, -999_ip, 399_ip, 'J2000', epochs(1), epochs(n), 'ORBIT A', 7_ip, int(n, ip), &
                        states, epochs)
        call ctx%spkw09(handle, -999_ip, 399_ip, 'J2000', epochs(1) + 20000.0_wp, epochs(n) + 20000.0_wp, &
                        'ORBIT B', 5_ip, int(n, ip), states, epochs + 20000.0_wp)
        call ctx%spkcls(handle)
        call check(.not. ctx%failed(), 'wrote the SPK')
        if (ctx%failed()) then
            call ctx%reset()
            return
        end if

        ok = open_kernel(spice, file, k, msg)
        call check(ok, 'open_kernel: '//msg)
        if (.not. ok) return
        call check(k%kind == kind_spk, 'kind is SPK')
        call check(trim(k%ifname) == 'peppermill test', 'internal file name')
        call check(k%nd == 2 .and. k%ni == 6, 'ND = 2, NI = 6')
        call check(k%nseg == 2, 'two segments')
        call check(k%segs(1)%body == -999 .and. k%segs(1)%center == 399, 'target and center')
        call check(k%segs(1)%frame == 1 .and. k%segs(1)%dtype == 9, 'frame J2000, type 9')
        call check(trim(k%segs(2)%name) == 'ORBIT B', 'segment name')
        call check(abs(k%segs(2)%tend - 30000.0_wp) < 1.0e-9_wp, 'segment stop')
        call check(center_label(ctx, k, k%segs(1)) == 'EARTH (399)', 'center label: '//center_label(ctx, k, k%segs(1)))
        call check(frame_label(ctx, k, k%segs(1)) == 'J2000', 'frame label')

        details = segment_details(spice, k, 1)
        call check(index(details, 'Degree:') > 0 .and. index(details, ' 7') > 0, 'details: degree 7')
        call check(index(details, 'States:') > 0 .and. index(details, '101') > 0, 'details: 101 states')

        call object_coverage(k, -999, ua, ub, nu)
        call check(nu == 2, 'coverage: two disjoint intervals')
        if (nu == 2) call check(near(ua(2), 20000.0_wp) .and. near(ub(2), 30000.0_wp), 'second interval 20000 to 30000')

        call sample_states(spice, k, 1, -1.0e9_wp, 1.0e9_wp, 11, t, x, ok, msg)
        call check(ok .and. size(t) == 11, 'sample 11 states: '//msg)
        if (ok) then
            call check(near(t(1), 0.0_wp) .and. near(t(11), 10000.0_wp), 'samples clipped to the segment')
            call check(all(abs(norm2(x(1:3, :), dim=1) - r) < 1.0e-3_wp), 'radius of the circular orbit')
        end if
        call close_kernel(spice, k)
        call check(k%handle == 0, 'closed')
    end subroutine test_written_spk

    !> Times and other text.
    subroutine test_text()
        write (*, '(A)') 'text'
        call check(time_string(ctx, 0.0_wp, time_tdb) == '2000-01-01 12:00:00.000 TDB', &
                   'J2000 in TDB: '//time_string(ctx, 0.0_wp, time_tdb))
        call check(time_string(ctx, 0.0_wp, time_jd) == 'JD 2451545.000000', 'J2000 as a Julian date')
        call check(body_name(ctx, 301) == 'MOON', 'built-in body name')
        call check(body_name(ctx, 123456) == '123456', 'unknown body: its code')
        call check(duration_string(3.0_wp*spd) == '3.00 d', 'duration in days')
        call check(basename('/a/b/c.bsp') == 'c.bsp', 'basename')
    end subroutine test_text

    subroutine test_merge()
        real(wp), allocatable :: ua(:), ub(:)
        integer :: n
        write (*, '(A)') 'merge_intervals'
        call merge_intervals([5.0_wp, 0.0_wp, 2.0_wp, 10.0_wp], [6.0_wp, 3.0_wp, 4.0_wp, 11.0_wp], ua, ub, n)
        call check(n == 3, 'three intervals')
        if (n == 3) call check(all(near(ua(1:3), [0.0_wp, 5.0_wp, 10.0_wp])) .and. all(near(ub(1:3), [4.0_wp, 6.0_wp, 11.0_wp])), &
                               'union is sorted and disjoint')
    end subroutine test_merge

    !> The kernels of `pixi run kernels`, if present.
    subroutine test_data_kernels()
        type(kernel_t) :: k
        character(len=:), allocatable :: msg
        logical :: exists, ok
        write (*, '(A)') 'data/ kernels'
        inquire (file='data/naif0012.tls', exist=exists)
        if (exists) then
            ok = open_kernel(spice, 'data/naif0012.tls', k, msg)
            call check(ok .and. k%kind == kind_text .and. trim(k%ktype) == 'LSK', 'naif0012.tls is an LSK')
            call check(time_string(ctx, 0.0_wp, time_utc) == '2000-01-01 11:58:55.816 UTC', &
                       'UTC with the LSK: '//time_string(ctx, 0.0_wp, time_utc))
        else
            write (*, '(A)') '  skip  data/naif0012.tls (pixi run kernels)'
        end if
        inquire (file='data/de440s.bsp', exist=exists)
        if (exists) then
            ok = open_kernel(spice, 'data/de440s.bsp', k, msg)
            call check(ok .and. k%nseg == 14, 'de440s.bsp has 14 segments')
            call check(index(k%comments, 'DE440') > 0 .or. index(k%comments, 'de440') > 0, 'de440s comments')
            call check(index(segment_details(spice, k, 1), 'Chebyshev') > 0, 'de440s type 2')
            call close_kernel(spice, k)
        else
            write (*, '(A)') '  skip  data/de440s.bsp (pixi run kernels)'
        end if
        inquire (file='data/moon_pa_de440_200625.bpc', exist=exists)
        if (exists) then
            ok = open_kernel(spice, 'data/moon_pa_de440_200625.bpc', k, msg)
            call check(ok .and. k%kind == kind_pck .and. k%nseg > 0, 'lunar PCK is a binary PCK')
            call close_kernel(spice, k)
        end if
    end subroutine test_data_kernels

end program test_kernels
