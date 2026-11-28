!> peppermill: a viewer for SPICE kernels.
!>
!>     peppermill [kernel ...]
!>     peppermill --screenshot out.png [--tab N] [--select K:I] [kernel ...]
!>
!> `--screenshot` saves the window to an image and quits (with
!> QT_QPA_PLATFORM=offscreen, no display is needed); `--tab` picks the tab
!> shown (0 Summary, 1 Segments, 2 Coverage, 3 Plot, 4 Comments), and
!> `--select K:I` selects segment I of the K-th kernel, and `--plot-mode M`
!> the plot (0 distance, 1 position, 2 velocity, 3 speed, 4-6 trajectory
!> X-Y, X-Z, Y-Z).
program peppermill

    use qt
    use peppermill_app
    implicit none

    type(QApplication) :: app
    type(app_t), target :: s
    type(qt_string), allocatable :: files(:)
    character(len=4096) :: arg
    character(len=:), allocatable :: screenshot
    integer :: i, n, tab, k, iseg, colon, ios, status, mode

    app = QApplication()
    call QApplication_setOrganizationName('peppermill')
    call QApplication_setApplicationName('peppermill')

    allocate (files(0))
    screenshot = ''
    tab = -1
    mode = -1
    k = 0
    iseg = 0
    n = command_argument_count()
    i = 1
    do while (i <= n)
        call get_command_argument(i, arg)
        select case (trim(arg))
        case ('--screenshot')
            i = i + 1
            call get_command_argument(i, arg)
            screenshot = trim(arg)
        case ('--tab')
            i = i + 1
            call get_command_argument(i, arg)
            read (arg, *, iostat=ios) tab
        case ('--plot-mode')
            i = i + 1
            call get_command_argument(i, arg)
            read (arg, *, iostat=ios) mode
        case ('--select')
            i = i + 1
            call get_command_argument(i, arg)
            colon = index(arg, ':')
            if (colon > 0) then
                read (arg(1:colon - 1), *, iostat=ios) k
                read (arg(colon + 1:), *, iostat=ios) iseg
            end if
        case ('-h', '--help')
            write (*, '(A)') 'usage: peppermill [--screenshot out.png] [--tab N] [--select K:I] [--plot-mode M] [kernel ...]'
            stop
        case default
            files = [files, qt_string(trim(arg))]
        end select
        i = i + 1
    end do

    if (len(screenshot) > 0) call schedule_screenshot(s, screenshot, 600)
    call build_window(s)
    if (size(files) > 0) call open_files(s, files)
    if (k > 0 .and. iseg > 0) call select_segment(s, k, iseg)
    if (tab >= 0) call s%tabs%setCurrentIndex(tab)
    if (mode >= 0) call s%plot_mode%setCurrentIndex(mode)
    status = app%exec()

end program peppermill
