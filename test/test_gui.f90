!> Tests of the window (offscreen): selecting rows of the kernel list shows
!> the right kernel and object.
program test_gui

    use qt
    use pepper_module, only: pepper_instance, pepper_context, wp, ip
    use peppermill_app
    implicit none

    type(QApplication) :: app
    type(app_t), target :: s
    type(pepper_instance), target :: writer
    type(QTreeWidgetItem) :: top, child
    type(qt_string) :: files(2)
    type(QWheelEvent) :: wheel
    type(QMouseEvent) :: mouse
    real(wp) :: a, b
    logical :: handled
    integer :: i
    integer :: nfail = 0

    app = QApplication()
    call write_spk(writer, 'build/test_gui_a.bsp', [-901, -902])
    call write_spk(writer, 'build/test_gui_b.bsp', [-911, -912, -913])

    s%quiet = .true.
    call build_window(s)
    files(1)%s = 'build/test_gui_a.bsp'
    files(2)%s = 'build/test_gui_b.bsp'
    call open_files(s, files)
    call check(s%nk == 2, 'two kernels open')
    call check(s%files%topLevelItemCount() == 2, 'two rows in the kernel list')

    ! an object of the second kernel: the second kernel, filtered to that object
    top = s%files%topLevelItem(1)
    child = top%child(2)                       ! the third object, -913
    call s%files%setCurrentItem(child)
    call check(s%current == 2, 'object row selects its own kernel (got '//itoa(s%current)//')')
    call check(s%filtered .and. s%filter_body == -913, 'object row filters to its object')
    call check(s%segments%topLevelItemCount() == 1, 'one segment shown for the object')
    call check(s%window%windowTitle() == 'test_gui_b.bsp - peppermill', 'title names the kernel')

    ! the first kernel's own row: that kernel, all its segments
    top = s%files%topLevelItem(0)
    call s%files%setCurrentItem(top)
    call check(s%current == 1 .and. .not. s%filtered, 'kernel row selects the kernel, unfiltered')
    call check(s%segments%topLevelItemCount() == 2, 'all segments of the kernel shown')

    ! the coverage timeline never shows more than the data's extent
    call s%tabs%setCurrentIndex(tab_coverage)
    call QApplication_processEvents()
    a = s%tl_t0                                ! the fitted view: the full extent
    b = s%tl_t1
    call check(b > a, 'timeline fitted to the data')
    call wheel_at(600.0_wp, -1200)             ! zoom out ten notches
    call check(s%tl_t0 == a .and. s%tl_t1 == b, 'zooming out stops at the data''s extent')
    call wheel_at(600.0_wp, 480)               ! zoom in
    call check(s%tl_t0 > a .and. s%tl_t1 < b, 'zooming in narrows the view')
    ! drag far to the right (pans toward earlier times), on a header row (no bar there)
    mouse = QMouseEvent(QEvent_MouseButtonPress, 600.0_wp, 35.0_wp, Qt_LeftButton, buttons=Qt_LeftButton)
    handled = QCoreApplication_sendEvent(s%timeline, mouse)
    call mouse%delete()
    mouse = QMouseEvent(QEvent_MouseMove, 20000.0_wp, 35.0_wp, Qt_NoButton, buttons=Qt_LeftButton)
    handled = QCoreApplication_sendEvent(s%timeline, mouse)
    call mouse%delete()
    mouse = QMouseEvent(QEvent_MouseButtonRelease, 20000.0_wp, 35.0_wp, Qt_LeftButton, buttons=Qt_NoButton)
    handled = QCoreApplication_sendEvent(s%timeline, mouse)
    call mouse%delete()
    call check(s%tl_t0 == a .and. s%tl_t1 < b, 'panning stops at the start of the data')
    do i = 1, 5
        call wheel_at(900.0_wp, -1200)
    end do
    call check(s%tl_t0 == a .and. abs(s%tl_t1 - b) <= 1.0e-9_wp*(b - a), 'zooming out again ends at the full extent')

    if (nfail > 0) then
        write (*, '(I0,A)') nfail, ' check(s) failed'
        error stop 1
    end if
    write (*, '(A)') 'all checks passed'

contains

    !> Turn the mouse wheel over the timeline at x (`delta`: 120 per notch, > 0 zooms in).
    subroutine wheel_at(x, delta)
        real(wp), intent(in) :: x
        integer, intent(in) :: delta
        logical :: handled
        wheel = QWheelEvent(x, 100.0_wp, 0, delta)
        handled = QCoreApplication_sendEvent(s%timeline, wheel)
        call wheel%delete()
    end subroutine wheel_at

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

    function itoa(i) result(str)
        integer, intent(in) :: i
        character(len=:), allocatable :: str
        character(len=16) :: buf
        write (buf, '(I0)') i
        str = trim(buf)
    end function itoa

    !> An SPK with one type 9 segment (a circular orbit about the Earth) per body.
    subroutine write_spk(spice, file, bodies)
        type(pepper_instance), target, intent(inout) :: spice
        character(len=*), intent(in) :: file
        integer, intent(in) :: bodies(:)
        integer, parameter :: n = 11
        type(pepper_context), pointer :: ctx
        real(wp) :: epochs(n), states(6, n)
        integer(ip) :: handle
        integer :: i, u
        logical :: exists
        ctx => spice%context()
        inquire (file=file, exist=exists)
        if (exists) then
            open (newunit=u, file=file)
            close (u, status='delete')
        end if
        do i = 1, n
            epochs(i) = 100.0_wp * (i - 1)
            states(:, i) = [7000.0_wp * cos(1.0e-3_wp * epochs(i)), 7000.0_wp * sin(1.0e-3_wp * epochs(i)), 0.0_wp, &
                            -7.0_wp * sin(1.0e-3_wp * epochs(i)), 7.0_wp * cos(1.0e-3_wp * epochs(i)), 0.0_wp]
        end do
        call ctx%spkopn(file, 'test', 0_ip, handle)
        do i = 1, size(bodies)
            call ctx%spkw09(handle, int(bodies(i), ip), 399_ip, 'J2000', epochs(1), epochs(n), 'SEG', 3_ip, &
                            int(n, ip), states, epochs)
        end do
        call ctx%spkcls(handle)
        if (ctx%failed()) error stop 'could not write '//file
    end subroutine write_spk

end program test_gui
