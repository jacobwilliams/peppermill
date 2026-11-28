!> The peppermill window: open SPICE kernels and see what is in them.
!>
!> * Left: the open kernels, each with the objects it has data for.
!> * Right, in tabs:
!>   - Summary: the file (kind, size, internal name, comments) and, per
!>     object, its centers, frames, data types and merged coverage.
!>   - Segments: every segment's descriptor in a sortable table; below it,
!>     the selected segment's details (record counts, degrees, steps, ...).
!>   - Coverage: a timeline of the segments of all open kernels; wheel to
!>     zoom, drag to pan, double-click to fit, click a bar to select it.
!>   - Plot: the selected SPK segment's states sampled with PEPPER: distance,
!>     position, velocity, speed, or the trajectory projected on a plane.
!>   - Comments: the comment area (binary kernels) or the text (text kernels).
!> * Kernels are opened with File > Open, by dropping files on the window,
!>   or from the command line. Text kernels (leapseconds, frames, SCLK, ...)
!>   are loaded into the kernel pool: with a leapseconds kernel, times are
!>   shown in UTC; with SCLK kernels, CK segments get times.
module peppermill_app

    use qt
    use iso_c_binding, only: c_double
    use pepper_module, only: pepper_instance, pepper_context, wp, ip
    use peppermill_text
    use peppermill_kernels
    use peppermill_axes
    implicit none
    private

    public :: app_t, build_window, open_files, select_segment, schedule_screenshot

    character(len=*), parameter :: app_name = 'peppermill'
    character(len=*), parameter :: filter_spice = &
                                   'SPICE kernels (*.bsp *.bc *.bpc *.bds *.bdb *.bes *.tls *.tpc *.tf *.ti *.tsc *.tm *.txt *.ker)'
    character(len=*), parameter :: filter_binary = 'Binary kernels (*.bsp *.bc *.bpc *.bds *.bes)'
    character(len=*), parameter :: kernel_filter = filter_spice//';;'//filter_binary//';;All files (*)'

    !> Tab indices.
    integer, parameter, public :: tab_summary = 0, tab_segments = 1, tab_coverage = 2, tab_plot = 3, tab_comments = 4

    !> Plot modes (the combo box's indices).
    integer, parameter :: plot_distance = 0, plot_position = 1, plot_velocity = 2, plot_speed = 3, &
                          plot_xy = 4, plot_xz = 5, plot_yz = 6

    !> Layout of the coverage timeline.
    integer, parameter :: tl_label_w = 240, tl_axis_h = 30, tl_row_h = 22

    !> The one PEPPER instance: loaded text kernels, open files.
    type(pepper_instance), target, save :: spice

    !> A row of the coverage timeline: a kernel's header, or one of its objects.
    type :: row_t
        integer :: k = 0
        integer :: body = 0
        logical :: header = .false.
    end type row_t

    !> The application's state.
    type :: app_t
        ! widgets
        type(QMainWindow) :: window
        type(QStatusBar) :: status
        type(QTreeWidget) :: files
        type(QTabWidget) :: tabs
        type(QTextBrowser) :: summary
        type(QTreeWidget) :: segments
        type(QPlainTextEdit) :: details
        type(QPlainTextEdit) :: comments
        type(QtfWidget) :: timeline
        type(QScrollArea) :: timeline_scroll
        type(QtfWidget) :: plot
        type(QComboBox) :: plot_mode
        type(QSpinBox) :: plot_samples
        type(QLabel) :: plot_title
        type(QComboBox) :: time_combo
        type(QAction) :: close_action, close_all_action
        ! kernels
        type(kernel_t), allocatable :: kernels(:)
        integer :: nk = 0
        integer :: current = 0          !! the kernel shown (0: none)
        integer :: current_seg = 0      !! its selected segment (0: none)
        integer :: filter_body = 0      !! show only this object's segments, if `filtered`
        logical :: filtered = .false.
        integer :: time_mode = time_utc
        logical :: updating = .false.   !! true while the views are filled (ignore their signals)
        ! coverage timeline
        type(row_t), allocatable :: rows(:)
        integer :: nrows = 0
        real(wp) :: tl_t0 = 0.0_wp, tl_t1 = 0.0_wp
        logical :: tl_fit = .true.
        logical :: tl_dragging = .false.
        real(wp) :: tl_drag_x = 0.0_wp, tl_drag_t0 = 0.0_wp, tl_drag_t1 = 0.0_wp
        ! plot
        real(wp), allocatable :: pt(:), px(:, :)
        integer :: plot_k = 0, plot_i = 0
        real(wp) :: pl_t0 = 0.0_wp, pl_t1 = 0.0_wp
        real(wp) :: pl_x0 = 0.0_wp, pl_x1 = 1.0_wp, pl_y0 = 0.0_wp, pl_y1 = 1.0_wp  !! plot area (pixels), from the last paint
        logical :: pl_dragging = .false.
        real(wp) :: pl_drag_x = 0.0_wp, pl_drag_t0 = 0.0_wp, pl_drag_t1 = 0.0_wp
        character(len=:), allocatable :: plot_msg
        ! misc
        character(len=:), allocatable :: last_dir
        character(len=:), allocatable :: screenshot
        logical :: quiet = .false.      !! no message boxes (screenshots)
    end type app_t

    !> Colors of the kernels on the timeline (by kernel index).
    type(QColor), parameter :: palette(8) = [QColor(52, 120, 198), QColor(230, 126, 34), QColor(46, 160, 90), &
                                             QColor(200, 60, 70), QColor(142, 94, 182), QColor(30, 160, 170), &
                                             QColor(190, 150, 30), QColor(120, 120, 120)]
    !> Colors of the painted views (timeline, plots), from the application's
    !> palette (see [[load_colors]]), so that they follow light and dark mode.
    type(QColor), save :: c_bg = QColor(255, 255, 255)     !! background
    type(QColor), save :: c_fg = QColor(0, 0, 0)           !! text
    type(QColor), save :: c_dim = QColor(128, 128, 128)    !! secondary text, axes
    type(QColor), save :: c_grid = QColor(230, 230, 230)   !! grid lines
    type(QColor), save :: c_band = QColor(240, 242, 245)   !! header bands

    type(QColor), parameter :: series_colors(3) = [QColor(210, 60, 50), QColor(40, 150, 70), QColor(40, 100, 210)]

contains

    ! ==================================================================
    ! building the window

    !> Create the main window and its widgets.
    subroutine build_window(s)
        type(app_t), target, intent(inout) :: s
        type(QWidget) :: plot_page, plot_bar_w
        type(QVBoxLayout) :: plot_layout
        type(QHBoxLayout) :: plot_bar
        type(QSplitter) :: split, seg_split
        type(QMenuBar) :: bar
        type(QMenu) :: file_menu, view_menu, help_menu
        type(QToolBar) :: tools
        type(QAction) :: act
        type(QPushButton) :: fit
        type(QLabel) :: label, hint
        type(QSettings) :: settings
        type(pepper_context), pointer :: ctx
        character(len=8) :: none

        ctx => spice%context()
        none = 'NONE'
        call ctx%errprt('SET', none)        ! errors are shown in the window, not printed
        allocate (s%kernels(8))
        allocate (s%rows(0), s%pt(0), s%px(6, 0))
        s%plot_msg = 'Select an SPK segment to plot its states.'

        settings = QSettings(app_name, app_name)
        s%last_dir = settings%stringValue('lastDir', QDir_currentPath())
        call settings%delete()

        s%window = QMainWindow()
        call s%window%setWindowTitle(app_name)
        call s%window%resize(1280, 800)
        call s%window%setAcceptDrops(.true.)
        call s%window%dragEnterEvent%connect(on_drag_enter, s)
        call s%window%dropEvent%connect(on_drop, s)
        s%status = s%window%statusBar()

        ! left: the kernels and their objects
        s%files = QTreeWidget()
        call s%files%setColumnCount(2)
        call s%files%setHeaderLabels([character(len=6) :: 'Kernel', 'Kind'])
        call s%files%currentItemChanged%connect(on_file_item, s)

        ! right: the tabs
        s%tabs = QTabWidget()
        call s%tabs%setDocumentMode(.true.)

        s%summary = QTextBrowser()
        call s%summary%setOpenExternalLinks(.true.)
        call s%tabs%addTab(s%summary, 'Summary')

        seg_split = QSplitter(Qt_Vertical)
        s%segments = QTreeWidget()
        call s%segments%setColumnCount(9)
        call s%segments%setHeaderLabels([character(len=16) :: '#', 'Object', 'Center', 'Frame', 'Type', &
                                         'Start', 'Stop', 'Duration', 'Name'])
        call s%segments%setAlternatingRowColors(.true.)
        call s%segments%setSortingEnabled(.true.)
        call s%segments%sortItems(0, Qt_AscendingOrder)
        call s%segments%currentItemChanged%connect(on_segment_item, s)
        call s%segments%itemDoubleClicked%connect(on_segment_double, s)
        call seg_split%addWidget(s%segments)
        s%details = QPlainTextEdit()
        call s%details%setReadOnly(.true.)
        call s%details%setLineWrapMode(QPlainTextEdit_NoWrap)
        call s%details%setFont(QFont(QFontDatabase_fixedFamily(), 11.0_c_double))
        call s%details%setPlaceholderText('Select a segment to see its details.')
        call seg_split%addWidget(s%details)
        call seg_split%setSizes([480, 260])
        call s%tabs%addTab(seg_split, 'Segments')

        s%timeline = QtfWidget()
        call s%timeline%setMouseTracking(.true.)
        call s%timeline%paintEvent%connect(on_paint_timeline, s)
        call s%timeline%mousePressEvent%connect(on_timeline_press, s)
        call s%timeline%mouseMoveEvent%connect(on_timeline_move, s)
        call s%timeline%mouseReleaseEvent%connect(on_timeline_release, s)
        call s%timeline%mouseDoubleClickEvent%connect(on_timeline_double, s)
        call s%timeline%wheelEvent%connect(on_timeline_wheel, s)
        s%timeline_scroll = QScrollArea()
        call s%timeline_scroll%setWidget(s%timeline)
        call s%timeline_scroll%setWidgetResizable(.true.)
        call s%tabs%addTab(s%timeline_scroll, 'Coverage')

        plot_page = QWidget()
        plot_layout = QVBoxLayout(plot_page)
        call plot_layout%setContentsMargins(6, 6, 6, 6)
        plot_bar_w = QWidget()
        plot_bar = QHBoxLayout(plot_bar_w)
        call plot_bar%setContentsMargins(0, 0, 0, 0)
        s%plot_title = QLabel('')
        call plot_bar%addWidget(s%plot_title, 1)
        label = QLabel('Show')
        call plot_bar%addWidget(label)
        s%plot_mode = QComboBox()
        call s%plot_mode%addItem('Distance from center')
        call s%plot_mode%addItem('Position components')
        call s%plot_mode%addItem('Velocity components')
        call s%plot_mode%addItem('Speed')
        call s%plot_mode%addItem('Trajectory (X-Y)')
        call s%plot_mode%addItem('Trajectory (X-Z)')
        call s%plot_mode%addItem('Trajectory (Y-Z)')
        call s%plot_mode%currentIndexChanged%connect(on_plot_mode, s)
        call plot_bar%addWidget(s%plot_mode)
        label = QLabel('Samples')
        call plot_bar%addWidget(label)
        s%plot_samples = QSpinBox()
        call s%plot_samples%setRange(10, 100000)
        call s%plot_samples%setSingleStep(100)
        call s%plot_samples%setValue(1000)
        call s%plot_samples%valueChanged%connect(on_plot_samples, s)
        call plot_bar%addWidget(s%plot_samples)
        fit = QPushButton('Fit')
        call fit%setToolTip('Show the whole segment')
        call fit%clicked%connect(on_plot_fit, s)
        call plot_bar%addWidget(fit)
        call plot_layout%addWidget(plot_bar_w)
        s%plot = QtfWidget()
        call s%plot%setMouseTracking(.true.)
        call s%plot%paintEvent%connect(on_paint_plot, s)
        call s%plot%mousePressEvent%connect(on_plot_press, s)
        call s%plot%mouseMoveEvent%connect(on_plot_move, s)
        call s%plot%mouseReleaseEvent%connect(on_plot_release, s)
        call s%plot%mouseDoubleClickEvent%connect(on_plot_double, s)
        call s%plot%wheelEvent%connect(on_plot_wheel, s)
        call plot_layout%addWidget(s%plot, 1)
        hint = QLabel('Time plots: wheel to zoom, drag to pan, double-click to fit (states are sampled again).')
        call load_colors()
        call hint%setStyleSheet('color: '//c_dim%name()//'; font-size: 11px;')
        call plot_layout%addWidget(hint)
        call s%tabs%addTab(plot_page, 'Plot')

        s%comments = QPlainTextEdit()
        call s%comments%setReadOnly(.true.)
        call s%comments%setLineWrapMode(QPlainTextEdit_NoWrap)
        call s%comments%setFont(QFont(QFontDatabase_fixedFamily(), 11.0_c_double))
        call s%tabs%addTab(s%comments, 'Comments')

        split = QSplitter(Qt_Horizontal)
        call split%addWidget(s%files)
        call split%addWidget(s%tabs)
        call split%setStretchFactor(1, 1)
        call split%setSizes([300, 980])
        call s%window%setCentralWidget(split)

        ! menus and tool bar
        bar = s%window%menuBar()
        file_menu = bar%addMenu('&File')
        tools = s%window%addToolBar('Main')
        call tools%setObjectName('main-toolbar')

        act = QAction('&Open kernels...', s%window)
        call act%setStandardShortcut(QKeySequence_Open)
        call act%setStatusTip('Open SPICE kernels (binary or text)')
        call act%triggered%connect(on_open, s)
        call file_menu%addAction(act)
        call tools%addAction(act)

        s%close_action = QAction('&Close kernel', s%window)
        call s%close_action%setStandardShortcut(QKeySequence_Close)
        call s%close_action%triggered%connect(on_close, s)
        call file_menu%addAction(s%close_action)
        call tools%addAction(s%close_action)

        s%close_all_action = QAction('Close &all', s%window)
        call s%close_all_action%triggered%connect(on_close_all, s)
        call file_menu%addAction(s%close_all_action)
        call file_menu%addSeparator()

        act = QAction('&Quit', s%window)
        call act%setStandardShortcut(QKeySequence_Quit)
        call act%triggered%connect(on_quit)
        call file_menu%addAction(act)

        view_menu = bar%addMenu('&View')
        act = QAction('&Fit coverage', s%window)
        call act%setShortcut('Ctrl+0')
        call act%triggered%connect(on_timeline_fit, s)
        call view_menu%addAction(act)

        call tools%addSeparator()
        label = QLabel(' Times: ')
        call tools%addWidget(label)
        s%time_combo = QComboBox()
        call s%time_combo%addItem('UTC (needs a leapseconds kernel)')
        call s%time_combo%addItem('TDB calendar')
        call s%time_combo%addItem('ET (TDB seconds past J2000)')
        call s%time_combo%addItem('Julian date (TDB)')
        call s%time_combo%currentIndexChanged%connect(on_time_mode, s)
        call tools%addWidget(s%time_combo)

        help_menu = bar%addMenu('&Help')
        act = QAction('&About peppermill', s%window)
        call act%triggered%connect(on_about, s)
        call help_menu%addAction(act)

        call refresh_all(s)
        call s%status%showMessage('Open kernels with File > Open, or drop them on the window.')
        call s%window%show()
    end subroutine build_window

    ! ==================================================================
    ! opening and closing kernels

    !> Open the files (paths), then show the first one opened.
    subroutine open_files(s, paths)
        type(app_t), intent(inout) :: s
        type(qt_string), intent(in) :: paths(:)
        integer :: i, first, before, k
        character(len=:), allocatable :: errors, msg, path
        logical :: text_loaded
        errors = ''
        first = 0
        text_loaded = .false.
        do i = 1, size(paths)
            path = paths(i)%s
            if (len(path) >= 7) then
                if (path(1:7) == 'file://') path = QUrl_toLocalFile(path)
            end if
            if (len_trim(path) == 0) cycle
            k = find_kernel(s, path)
            if (k > 0) then                         ! already open: show it
                if (first == 0) first = k
                cycle
            end if
            before = s%nk
            call open_one(s, path, '', msg)
            if (len(msg) > 0) errors = errors//msg//new_line('a')
            if (s%nk > before) then
                if (first == 0) first = before + 1
                do k = before + 1, s%nk
                    if (s%kernels(k)%kind == kind_text .or. s%kernels(k)%kind == kind_meta) text_loaded = .true.
                end do
                s%last_dir = dirname(path)
            end if
        end do
        if (text_loaded) then
            do k = 1, s%nk
                call refresh_times(spice, s%kernels(k))
            end do
        end if
        call remember_dir(s)
        s%tl_fit = .true.
        call refresh_all(s)
        if (first > 0) call select_kernel(s, first, .false., 0)
        if (len(errors) > 0) call report(s, errors)
        call s%status%showMessage(itoa(s%nk)//' kernel(s) open', 5000)
    end subroutine open_files

    !> Open one file; a meta-kernel's kernels are opened too.
    subroutine open_one(s, path, source, msg)
        type(app_t), intent(inout) :: s
        character(len=*), intent(in) :: path, source
        character(len=:), allocatable, intent(out) :: msg
        type(kernel_t) :: k
        type(pepper_context), pointer :: ctx
        character(len=1024) :: file, srcfil
        character(len=32) :: filtyp
        integer(ip) :: count, handle, i
        logical :: found, ok
        character(len=:), allocatable :: sub_msg

        ok = open_kernel(spice, path, k, msg, furnish=len(source) == 0)
        if (.not. ok) then
            if (len(msg) == 0) msg = 'Cannot open '//path
            msg = basename(path)//': '//msg
            return
        end if
        k%source = source
        call append_kernel(s, k)
        if (k%kind /= kind_meta) return

        ! the kernels the meta-kernel loaded
        ctx => spice%context()
        call ctx%ktotal('ALL', count)
        do i = 1, count
            call ctx%kdata(i, 'ALL', file, filtyp, srcfil, handle, found)
            if (ctx%failed()) then
                call ctx%reset()
                exit
            end if
            if (.not. found) cycle
            if (trim(srcfil) /= trim(path)) cycle
            if (find_kernel(s, trim(file)) > 0) cycle
            call open_one(s, trim(file), trim(path), sub_msg)
            if (len(sub_msg) > 0) msg = msg//sub_msg//new_line('a')
        end do
    end subroutine open_one

    !> Add a kernel to the list.
    subroutine append_kernel(s, k)
        type(app_t), intent(inout) :: s
        type(kernel_t), intent(in) :: k
        type(kernel_t), allocatable :: grown(:)
        if (s%nk == size(s%kernels)) then
            allocate (grown(2*s%nk))
            grown(1:s%nk) = s%kernels(1:s%nk)
            call move_alloc(grown, s%kernels)
        end if
        s%nk = s%nk + 1
        s%kernels(s%nk) = k
    end subroutine append_kernel

    !> The index of the open kernel `path` (0 if not open).
    integer function find_kernel(s, path) result(k)
        type(app_t), intent(in) :: s
        character(len=*), intent(in) :: path
        do k = 1, s%nk
            if (s%kernels(k)%path == trim(path)) return
        end do
        k = 0
    end function find_kernel

    !> Close kernel `k` (and, for a meta-kernel, the kernels it loaded).
    subroutine close_index(s, k)
        type(app_t), intent(inout) :: s
        integer, intent(in) :: k
        character(len=:), allocatable :: path
        integer :: j
        if (k < 1 .or. k > s%nk) return
        path = s%kernels(k)%path
        if (s%kernels(k)%kind == kind_meta) then
            j = s%nk
            do while (j >= 1)                  ! its kernels first (they are after it)
                if (j /= k .and. s%kernels(j)%source == path) call remove_index(s, j)
                j = j - 1
            end do
        end if
        call remove_index(s, find_kernel(s, path))
    end subroutine close_index

    !> Close and remove kernel `k` from the list.
    subroutine remove_index(s, k)
        type(app_t), intent(inout) :: s
        integer, intent(in) :: k
        integer :: j
        if (k < 1 .or. k > s%nk) return
        call close_kernel(spice, s%kernels(k))
        do j = k, s%nk - 1
            s%kernels(j) = s%kernels(j + 1)
        end do
        s%nk = s%nk - 1
        if (s%current == k) then
            s%current = 0
            s%current_seg = 0
        else if (s%current > k) then
            s%current = s%current - 1
        end if
        if (s%plot_k == k) then
            s%plot_k = 0
            s%plot_i = 0
        else if (s%plot_k > k) then
            s%plot_k = s%plot_k - 1
        end if
    end subroutine remove_index

    !> The folder of a path.
    function dirname(path) result(dir)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: dir
        integer :: k
        k = max(index(path, '/', back=.true.), index(path, '\', back=.true.))
        if (k > 1) then
            dir = path(1:k - 1)
        else
            dir = '.'
        end if
    end function dirname

    !> Save the last folder used.
    subroutine remember_dir(s)
        type(app_t), intent(inout) :: s
        type(QSettings) :: settings
        settings = QSettings(app_name, app_name)
        call settings%setValue('lastDir', s%last_dir)
        call settings%delete()
    end subroutine remember_dir

    !> Show an error message (printed instead when there is no one to click OK).
    subroutine report(s, msg)
        type(app_t), intent(inout) :: s
        character(len=*), intent(in) :: msg
        integer :: answer
        if (s%quiet) then
            write (*, '(A)') msg
        else
            answer = QMessageBox_warning(app_name, msg, parent=s%window)
        end if
    end subroutine report

    ! ==================================================================
    ! filling the views

    !> Rebuild everything that depends on the open kernels.
    subroutine refresh_all(s)
        type(app_t), intent(inout) :: s
        call fill_files(s)
        call build_rows(s)
        if (s%tl_fit) call fit_timeline(s)
        if (s%current > 0) then
            call select_kernel(s, s%current, s%filtered, s%filter_body)
        else
            call show_nothing(s)
        end if
        call s%close_action%setEnabled(s%current > 0)
        call s%close_all_action%setEnabled(s%nk > 0)
        call s%timeline%update()
    end subroutine refresh_all

    !> The views when no kernel is selected.
    subroutine show_nothing(s)
        type(app_t), intent(inout) :: s
        s%updating = .true.
        call s%segments%clear()
        s%updating = .false.
        call s%details%setPlainText('')
        call s%comments%setPlainText('')
        call s%summary%setHtml(welcome_html(s))
        call s%window%setWindowTitle(app_name)
        call clear_plot(s)
    end subroutine show_nothing

    !> The summary page before a kernel is selected.
    function welcome_html(s) result(html)
        type(app_t), intent(in) :: s
        character(len=:), allocatable :: html
        html = '<h2>peppermill</h2><p>A viewer for SPICE kernels, built on '// &
               '<a href="https://github.com/jacobwilliams/pepper">PEPPER</a> and '// &
               '<a href="https://github.com/jacobwilliams/qt-fortran">qt-fortran</a>.</p>'
        if (s%nk == 0) then
            html = html//'<p>Open kernels with <b>File &gt; Open</b>, drop them on this window, or name them '// &
                   'on the command line.</p><ul>'// &
                   '<li><b>Binary kernels</b> (SPK, CK, binary PCK, DSK): their segments, coverage and comments.</li>'// &
                   '<li><b>Text kernels</b> (leapseconds, frames, SCLK, PCK) are loaded into the kernel pool: '// &
                   'with a leapseconds kernel times are shown in UTC; frame kernels name more frames; SCLK '// &
                   'kernels give CK segments times.</li>'// &
                   '<li><b>Meta-kernels</b> open every kernel they list.</li></ul>'
        else
            html = html//'<p>Select a kernel on the left.</p>'
        end if
    end function welcome_html

    !> The tree of kernels (and their objects).
    subroutine fill_files(s)
        type(app_t), intent(inout) :: s
        type(QTreeWidgetItem) :: item, child, select_item
        type(pepper_context), pointer :: ctx
        character(len=256) :: cols(2)
        integer, allocatable :: bodies(:)
        integer :: k, j, n
        ctx => spice%context()
        s%updating = .true.
        call s%files%clear()
        do k = 1, s%nk
            associate (kk => s%kernels(k))
                cols(1) = kk%name
                cols(2) = short_kind(kk)
                item = QTreeWidgetItem(s%files, cols)
                call item%setData(0, k)
                call item%setToolTip(0, kk%path)
                if (s%current == k .and. .not. s%filtered) select_item = item
                bodies = unique_bodies(kk)
                do j = 1, size(bodies)
                    cols(1) = object_label(ctx, kk, kk%segs(first_segment(kk, bodies(j))))
                    n = count(kk%segs(1:kk%nseg)%body == bodies(j))
                    cols(2) = itoa(n)//pick(n /= 1, ' segments', ' segment')
                    child = QTreeWidgetItem(item, cols)
                    call child%setData(0, k)
                    ! (column 1: one role per column, so the kernel index in column 0 is kept)
                    call child%setData(1, itoa(bodies(j)))
                    if (s%current == k .and. s%filtered .and. s%filter_body == bodies(j)) select_item = child
                end do
                if (size(bodies) <= 12) call item%setExpanded(.true.)
            end associate
        end do
        call s%files%resizeColumnToContents(0)
        if (.not. select_item%isNull()) call s%files%setCurrentItem(select_item)
        s%updating = .false.
    end subroutine fill_files

    !> A short kind for the kernel list.
    function short_kind(k) result(s)
        type(kernel_t), intent(in) :: k
        character(len=:), allocatable :: s
        select case (k%kind)
        case (kind_spk, kind_ck, kind_dsk)
            s = trim(k%ktype)
        case (kind_pck)
            s = 'PCK (binary)'
        case (kind_meta)
            s = 'Meta-kernel'
        case (kind_text)
            s = trim(k%ktype)//' (text)'
        case default
            s = trim(k%arch)//'/'//trim(k%ktype)
        end select
        if (len(k%source) > 0) s = s//' via '//basename(k%source)
    end function short_kind

    !> The kernel's objects, in the order they first appear.
    function unique_bodies(k) result(bodies)
        type(kernel_t), intent(in) :: k
        integer, allocatable :: bodies(:)
        integer :: i, n
        allocate (bodies(k%nseg))
        n = 0
        do i = 1, k%nseg
            if (any(bodies(1:n) == k%segs(i)%body)) cycle
            n = n + 1
            bodies(n) = k%segs(i)%body
        end do
        bodies = bodies(1:n)
    end function unique_bodies

    !> The first segment of object `body`.
    integer function first_segment(k, body) result(i)
        type(kernel_t), intent(in) :: k
        integer, intent(in) :: body
        do i = 1, k%nseg
            if (k%segs(i)%body == body) return
        end do
        i = 1
    end function first_segment

    !> Show kernel `k` (only object `body`'s segments if `filtered`).
    subroutine select_kernel(s, k, filtered, body)
        type(app_t), intent(inout) :: s
        integer, intent(in) :: k
        logical, intent(in) :: filtered
        integer, intent(in) :: body
        logical :: same
        if (k < 1 .or. k > s%nk) return
        same = s%current == k
        s%current = k
        s%filtered = filtered
        s%filter_body = body
        if (.not. same) s%current_seg = 0
        call s%window%setWindowTitle(s%kernels(k)%name//' - '//app_name)
        call s%summary%setHtml(summary_html(s, k))
        call fill_segments(s)
        if (.not. same) then
            if (len(s%kernels(k)%comments) > 0) then
                call s%comments%setPlainText(s%kernels(k)%comments)
            else
                call s%comments%setPlainText('(no comments)')
            end if
        end if
        call s%tabs%setTabText(tab_comments, &
                               pick(any(s%kernels(k)%kind == [kind_text, kind_meta]), 'Text', 'Comments'))
        call s%close_action%setEnabled(.true.)
        if (s%current_seg > 0) then
            call show_segment(s)
        else
            call s%details%setPlainText('')
        end if
        call s%timeline%update()
    end subroutine select_kernel

    !> The segments table of the current kernel.
    subroutine fill_segments(s)
        type(app_t), intent(inout) :: s
        type(QTreeWidgetItem) :: item, select_item
        type(QHeaderView) :: header
        type(pepper_context), pointer :: ctx
        character(len=256) :: cols(9)
        character(len=8) :: num
        integer :: i, c
        ctx => spice%context()
        s%updating = .true.
        call s%segments%setSortingEnabled(.false.)
        call s%segments%clear()
        associate (k => s%kernels(s%current))
            do i = 1, k%nseg
                associate (g => k%segs(i))
                    if (s%filtered .and. g%body /= s%filter_body) cycle
                    write (num, '(I6)') i            ! right-aligned: sorts as numbers
                    cols(1) = num
                    cols(2) = object_label(ctx, k, g)
                    cols(3) = center_label(ctx, k, g)
                    cols(4) = frame_label(ctx, k, g)
                    cols(5) = itoa(g%dtype)
                    if (g%et_valid) then
                        cols(6) = time_string(ctx, g%tbeg, s%time_mode)
                        cols(7) = time_string(ctx, g%tend, s%time_mode)
                        cols(8) = duration_string(g%tend - g%tbeg)
                    else if (k%kind == kind_ck) then
                        cols(6) = rtoa(g%raw_beg, '(F0.0)')//' ticks'
                        cols(7) = rtoa(g%raw_end, '(F0.0)')//' ticks'
                        cols(8) = ''
                    else
                        cols(6:8) = ''
                    end if
                    cols(9) = g%name
                    item = QTreeWidgetItem(s%segments, cols)
                    call item%setData(0, i)
                    call item%setToolTip(4, type_label(k%kind, g%dtype))
                    if (i == s%current_seg) select_item = item
                end associate
            end do
            select case (k%kind)
            case (kind_ck)
                call s%segments%setHeaderLabels([character(len=16) :: '#', 'Instrument', '', 'Frame', 'Type', &
                                                 'Start', 'Stop', 'Duration', 'Name'])
            case (kind_pck)
                call s%segments%setHeaderLabels([character(len=16) :: '#', 'Frame class', '', 'Frame', 'Type', &
                                                 'Start', 'Stop', 'Duration', 'Name'])
            case (kind_dsk)
                call s%segments%setHeaderLabels([character(len=16) :: '#', 'Body', 'Surface', 'Frame', 'Type', &
                                                 'Start', 'Stop', 'Duration', ''])
            case default
                call s%segments%setHeaderLabels([character(len=16) :: '#', 'Target', 'Center', 'Frame', 'Type', &
                                                 'Start', 'Stop', 'Duration', 'Name'])
            end select
            header = s%segments%header()
            call header%setSectionHidden(2, k%kind == kind_ck .or. k%kind == kind_pck)
        end associate
        do c = 0, 8
            call s%segments%resizeColumnToContents(c)
        end do
        call s%segments%setSortingEnabled(.true.)
        if (.not. select_item%isNull()) then
            call s%segments%setCurrentItem(select_item)
            call s%segments%scrollToItem(select_item)
        end if
        s%updating = .false.
    end subroutine fill_segments

    !> The summary page of kernel `k`.
    function summary_html(s, k) result(html)
        type(app_t), intent(inout) :: s
        integer, intent(in) :: k
        character(len=:), allocatable :: html
        type(pepper_context), pointer :: ctx
        integer, allocatable :: bodies(:)
        real(wp), allocatable :: ua(:), ub(:)
        real(wp) :: t0, t1
        integer :: j, i, n, nb
        logical :: found
        character(len=:), allocatable :: centers, frames, types, label
        character(len=:), allocatable :: head_style, stripe_style

        ctx => spice%context()
        call table_styles(head_style, stripe_style)
        associate (kk => s%kernels(k))
            html = '<h2>'//html_escape(kk%name)//'</h2><table cellspacing="0" cellpadding="3">'
            call row('Path', html_escape(kk%path))
            call row('Kind', kind_label(kk))
            call row('Size', human_bytes(kk%bytes))
            call row('Architecture', trim(kk%arch)//'/'//trim(kk%ktype))
            if (len(kk%source) > 0) call row('Listed in', html_escape(kk%source))
            if (kk%kind == kind_text .or. kk%kind == kind_meta) then
                call row('Kernel pool', pick(kk%in_pool .or. len(kk%source) > 0, 'loaded', 'listed'))
                call row('Lines', itoa(kk%ncomment_lines))
            end if
            if (trim(kk%arch) == 'DAF') then
                call row('Internal name', html_escape(trim(kk%ifname)))
                call row('Summary format', 'ND = '//itoa(kk%nd)//', NI = '//itoa(kk%ni))
            end if
            if (trim(kk%arch) == 'DAF' .or. trim(kk%arch) == 'DAS') then
                call row('Segments', itoa(kk%nseg))
                call row('Comment lines', itoa(kk%ncomment_lines))
                call kernel_time_range(kk, t0, t1, found)
                if (found) then
                    call row('Earliest', time_string(ctx, t0, s%time_mode))
                    call row('Latest', time_string(ctx, t1, s%time_mode))
                    call row('Span', duration_string(t1 - t0))
                else if (kk%kind == kind_ck .and. kk%nseg > 0) then
                    call row('Times', 'in ticks: load the SCLK and leapseconds kernels to convert them')
                end if
            end if
            html = html//'</table>'

            if (kk%nseg > 0) then
                bodies = unique_bodies(kk)
                nb = size(bodies)
                html = html//'<h3>'//itoa(nb)//pick(nb /= 1, ' objects', ' object')//'</h3>'// &
                       '<table border="0" cellspacing="0" cellpadding="3"><tr style="'//head_style//'">'// &
                       '<th align="left">'//object_heading(kk)//'</th>'
                if (kk%kind == kind_spk .or. kk%kind == kind_dsk) &
                    html = html//'<th align="left">'//pick(kk%kind == kind_spk, 'Center', 'Surface')//'</th>'
                html = html//'<th align="left">Frame</th><th align="left">Types</th>'// &
                       '<th align="right">Segments</th><th align="left">Start</th><th align="left">Stop</th></tr>'
                do j = 1, nb
                    centers = ''
                    frames = ''
                    types = ''
                    n = 0
                    do i = 1, kk%nseg
                        if (kk%segs(i)%body /= bodies(j)) cycle
                        n = n + 1
                        label = center_label(ctx, kk, kk%segs(i))
                        if (index(', '//centers//',', ', '//label//',') == 0) centers = join(centers, label)
                        label = frame_label(ctx, kk, kk%segs(i))
                        if (index(', '//frames//',', ', '//label//',') == 0) frames = join(frames, label)
                        label = itoa(kk%segs(i)%dtype)
                        if (index(', '//types//',', ', '//label//',') == 0) types = join(types, label)
                    end do
                    call object_coverage(kk, bodies(j), ua, ub, i)
                    html = html//'<tr'//pick(mod(j, 2) == 0, ' style="'//stripe_style//'"', '')//'><td>'// &
                           html_escape(object_label(ctx, kk, kk%segs(first_segment(kk, bodies(j)))))//'</td>'
                    if (kk%kind == kind_spk .or. kk%kind == kind_dsk) html = html//'<td>'//html_escape(centers)//'</td>'
                    html = html//'<td>'//html_escape(frames)//'</td><td>'//types//'</td><td align="right">'// &
                           itoa(n)//'</td>'
                    if (i == 0) then
                        html = html//'<td colspan="2">'//pick(kk%kind == kind_ck, '(times in ticks)', '')//'</td></tr>'
                    else
                        html = html//'<td>'//time_string(ctx, ua(1), s%time_mode)//'</td><td>'// &
                               time_string(ctx, ub(1), s%time_mode)//'</td></tr>'
                        do n = 2, i            ! gaps: one row per further interval
                            html = html//'<tr><td></td>'
                            if (kk%kind == kind_spk .or. kk%kind == kind_dsk) html = html//'<td></td>'
                            html = html//'<td></td><td></td><td></td><td>'//time_string(ctx, ua(n), s%time_mode)// &
                                   '</td><td>'//time_string(ctx, ub(n), s%time_mode)//'</td></tr>'
                        end do
                    end if
                end do
                html = html//'</table>'
            end if
            if (kk%kind == kind_text .or. kk%kind == kind_meta) &
                html = html//'<p>The text of the kernel is in the <b>Text</b> tab.</p>'
        end associate

    contains

        subroutine row(label, value)
            character(len=*), intent(in) :: label, value
            html = html//'<tr><td><b>'//label//'</b></td><td>'//value//'</td></tr>'
        end subroutine row

        function join(list, item) result(r)
            character(len=*), intent(in) :: list, item
            character(len=:), allocatable :: r
            if (len(list) == 0) then
                r = item
            else
                r = list//', '//item
            end if
        end function join

        function object_heading(kk) result(h)
            type(kernel_t), intent(in) :: kk
            character(len=:), allocatable :: h
            select case (kk%kind)
            case (kind_spk)
                h = 'Target'
            case (kind_ck)
                h = 'Instrument'
            case (kind_pck)
                h = 'Frame class'
            case (kind_dsk)
                h = 'Body'
            case default
                h = 'Object'
            end select
        end function object_heading

    end function summary_html

    !> Styles of the summary table's header row and striped rows: the
    !> palette's background tinted toward its text color, so that the text
    !> stays readable in light and dark color schemes (the AlternateBase
    !> role is not usable for this: on macOS in dark mode it is light gray).
    subroutine table_styles(head_style, stripe_style)
        character(len=:), allocatable, intent(out) :: head_style, stripe_style
        type(QPalette) :: pal
        type(QColor) :: base, text, c
        pal = QApplication_palette()
        base = pal%color(QPalette_Base)
        text = pal%color(QPalette_Text)
        call pal%delete()
        c = blend(base, text, 0.18_wp)
        head_style = 'background:'//c%name()
        c = blend(base, text, 0.07_wp)
        stripe_style = 'background:'//c%name()
    end subroutine table_styles

    !> Set the colors of the painted views from the application's palette.
    subroutine load_colors()
        type(QPalette) :: pal
        pal = QApplication_palette()
        c_bg = pal%color(QPalette_Base)
        c_fg = pal%color(QPalette_Text)
        call pal%delete()
        c_dim = blend(c_bg, c_fg, 0.55_wp)
        c_grid = blend(c_bg, c_fg, 0.12_wp)
        c_band = blend(c_bg, c_fg, 0.07_wp)
    end subroutine load_colors

    !> The color a fraction `f` of the way from `a` to `b`.
    function blend(a, b, f) result(c)
        type(QColor), intent(in) :: a, b
        real(wp), intent(in) :: f
        type(QColor) :: c
        c = QColor(nint(a%r + f * (b%r - a%r)), nint(a%g + f * (b%g - a%g)), nint(a%b + f * (b%b - a%b)))
    end function blend

    !> Select segment `i` of kernel `k` everywhere (table, details, plot, timeline).
    subroutine select_segment(s, k, i)
        type(app_t), intent(inout) :: s
        integer, intent(in) :: k, i
        type(QTreeWidgetItem) :: item
        if (k < 1 .or. k > s%nk) return
        if (i < 1 .or. i > s%kernels(k)%nseg) return
        if (k /= s%current .or. (s%filtered .and. s%kernels(k)%segs(i)%body /= s%filter_body)) then
            s%current_seg = i
            s%current = k
            s%filtered = .false.
            call fill_files(s)
            call select_kernel(s, k, .false., 0)
        end if
        s%current_seg = i
        s%updating = .true.
        item = s%segments%findData(i)
        if (.not. item%isNull()) then
            call s%segments%setCurrentItem(item)
            call s%segments%scrollToItem(item)
        end if
        s%updating = .false.
        call show_segment(s)
    end subroutine select_segment

    !> Show the current segment's details, and plot it.
    subroutine show_segment(s)
        type(app_t), intent(inout) :: s
        type(pepper_context), pointer :: ctx
        ctx => spice%context()
        associate (k => s%kernels(s%current))
            call s%details%setPlainText(segment_details(spice, k, s%current_seg))
            if (can_sample(k, s%current_seg)) then
                if (s%plot_k /= s%current .or. s%plot_i /= s%current_seg) then
                    s%plot_k = s%current
                    s%plot_i = s%current_seg
                    s%pl_t0 = k%segs(s%current_seg)%tbeg
                    s%pl_t1 = k%segs(s%current_seg)%tend
                    call sample_plot(s)
                end if
            else
                call clear_plot(s)
                s%plot_msg = 'Plots are for SPK segments; this is a segment of a '//kind_label(k)//'.'
            end if
            call s%status%showMessage(k%name//': segment '//itoa(s%current_seg)//', '// &
                                      object_label(ctx, k, k%segs(s%current_seg)), 6000)
        end associate
        call s%timeline%update()
    end subroutine show_segment

    ! ==================================================================
    ! coverage timeline

    !> The timeline's rows: each kernel with times, then its objects.
    subroutine build_rows(s)
        type(app_t), intent(inout) :: s
        integer, allocatable :: bodies(:)
        integer :: k, j, n
        logical :: found
        real(wp) :: t0, t1
        deallocate (s%rows)
        allocate (s%rows(0))
        n = 0
        do k = 1, s%nk
            call kernel_time_range(s%kernels(k), t0, t1, found)
            if (.not. found) cycle
            s%rows = [s%rows, row_t(k, 0, .true.)]
            bodies = unique_bodies(s%kernels(k))
            do j = 1, size(bodies)
                if (.not. any(s%kernels(k)%segs(1:s%kernels(k)%nseg)%body == bodies(j) .and. &
                              s%kernels(k)%segs(1:s%kernels(k)%nseg)%et_valid)) cycle
                s%rows = [s%rows, row_t(k, bodies(j), .false.)]
            end do
        end do
        s%nrows = size(s%rows)
        call s%timeline%setMinimumHeight(tl_axis_h + max(1, s%nrows)*tl_row_h + 12)
    end subroutine build_rows

    !> The timeline's full extent: the coverage of all open kernels, with a
    !> small margin. The view never shows more than this.
    subroutine timeline_extent(s, a, b)
        type(app_t), intent(in) :: s
        real(wp), intent(out) :: a, b
        real(wp) :: t0, t1, pad
        logical :: found, any_found
        integer :: k
        any_found = .false.
        a = huge(1.0_wp)
        b = -huge(1.0_wp)
        do k = 1, s%nk
            call kernel_time_range(s%kernels(k), t0, t1, found)
            if (.not. found) cycle
            any_found = .true.
            a = min(a, t0)
            b = max(b, t1)
        end do
        if (.not. any_found) then
            a = 0.0_wp
            b = 365.25_wp*spd
        end if
        if (b <= a) b = a + spd
        pad = 0.02_wp*(b - a)
        a = a - pad
        b = b + pad
    end subroutine timeline_extent

    !> Show all open kernels' coverage.
    subroutine fit_timeline(s)
        type(app_t), intent(inout) :: s
        call timeline_extent(s, s%tl_t0, s%tl_t1)
        s%tl_fit = .false.
    end subroutine fit_timeline

    !> Keep the view within the timeline's extent: no wider than it, and
    !> shifted back inside it if panned or zoomed past an end.
    subroutine clamp_timeline(s)
        type(app_t), intent(inout) :: s
        real(wp) :: a, b, span
        call timeline_extent(s, a, b)
        span = min(s%tl_t1 - s%tl_t0, b - a)
        if (s%tl_t0 < a) s%tl_t0 = a
        if (s%tl_t0 + span > b) s%tl_t0 = b - span
        s%tl_t1 = s%tl_t0 + span
    end subroutine clamp_timeline

    !> ET at pixel x of the timeline (width w).
    pure real(wp) function tl_time(s, x, w) result(t)
        type(app_t), intent(in) :: s
        real(wp), intent(in) :: x
        integer, intent(in) :: w
        t = s%tl_t0 + (x - tl_label_w)/max(1.0_wp, real(w - tl_label_w - 16, wp))*(s%tl_t1 - s%tl_t0)
    end function tl_time

    !> Pixel x of ET t on the timeline (width w).
    pure real(wp) function tl_x(s, t, w) result(x)
        type(app_t), intent(in) :: s
        real(wp), intent(in) :: t
        integer, intent(in) :: w
        x = tl_label_w + (t - s%tl_t0)/(s%tl_t1 - s%tl_t0)*real(w - tl_label_w - 16, wp)
    end function tl_x

    subroutine on_paint_timeline(painter, data)
        type(QPainter), intent(inout) :: painter
        class(*), intent(inout), optional :: data
        real(wp), allocatable :: ticks(:)
        character(len=20), allocatable :: labels(:)
        type(pepper_context), pointer :: ctx
        type(QColor) :: color
        real(wp) :: x, xa, xb, y, xr
        integer :: w, h, i, r, k
        character(len=:), allocatable :: text
        ctx => spice%context()
        call load_colors()
        select type (s => data)
        type is (app_t)
            w = painter%deviceWidth()
            h = painter%deviceHeight()
            xr = real(w - 16, wp)
            call painter%fillRect(0, 0, w, h, c_bg)
            call painter%setFont(QFont(pointSize=10.0_c_double))
            if (s%nrows == 0) then
                call painter%setPen(c_dim)
                call painter%drawText(0, 0, w, h, Qt_AlignCenter, &
                                      'No segments with times. Open SPK, binary PCK, DSK or CK kernels '// &
                                      '(File > Open, or drop files here).')
                return
            end if

            ! time axis and grid
            call time_ticks(s%tl_t0, s%tl_t1, max(2, (w - tl_label_w)/100), ticks, labels)
            call painter%setPen(QPen(c_grid, 1.0_c_double))
            do i = 1, size(ticks)
                x = tl_x(s, ticks(i), w)
                call painter%drawLine(x, real(tl_axis_h, wp), x, real(h, wp))
            end do
            call painter%setPen(c_dim)
            do i = 1, size(ticks)
                x = tl_x(s, ticks(i), w)
                call painter%drawText(x - 50.0_wp, 4.0_wp, 100.0_wp, real(tl_axis_h - 8, wp), &
                                      Qt_AlignCenter, trim(labels(i)))
            end do
            call painter%setPen(c_dim)
            call painter%drawLine(real(tl_label_w, wp), real(tl_axis_h, wp) - 0.5_wp, xr, real(tl_axis_h, wp) - 0.5_wp)
            call painter%drawText(4, 4, tl_label_w - 8, tl_axis_h - 8, ior(Qt_AlignLeft, Qt_AlignVCenter), 'TDB')

            ! rows
            do r = 1, s%nrows
                k = s%rows(r)%k
                y = real(tl_axis_h + (r - 1)*tl_row_h, wp)
                color = palette(mod(k - 1, size(palette)) + 1)
                if (s%rows(r)%header) then
                    call painter%fillRect(0.0_wp, y, real(w, wp), real(tl_row_h, wp), c_band)
                    call painter%fillRect(4.0_wp, y + 6.0_wp, 10.0_wp, 10.0_wp, color)
                    call painter%setFont(QFont(pointSize=10.0_c_double, bold=.true.))
                    call painter%setPen(merge(c_fg, c_dim, k == s%current))
                    call painter%drawText(20.0_wp, y, real(w - 24, wp), real(tl_row_h, wp), &
                                          ior(Qt_AlignLeft, Qt_AlignVCenter), &
                                          s%kernels(k)%name//'   '//short_kind(s%kernels(k)))
                    call painter%setFont(QFont(pointSize=10.0_c_double))
                    cycle
                end if
                associate (kk => s%kernels(k))
                    text = object_label(ctx, kk, kk%segs(first_segment(kk, s%rows(r)%body)))
                    call painter%setPen(c_fg)
                    call painter%drawText(20.0_wp, y, real(tl_label_w - 26, wp), real(tl_row_h, wp), &
                                          ior(Qt_AlignLeft, Qt_AlignVCenter), text)
                    call painter%setClipRect(real(tl_label_w, wp), y, xr - tl_label_w, real(tl_row_h, wp))
                    do i = 1, kk%nseg
                        associate (g => kk%segs(i))
                            if (g%body /= s%rows(r)%body .or. .not. g%et_valid) cycle
                            xa = max(tl_x(s, g%tbeg, w), real(tl_label_w - 2, wp))
                            xb = min(tl_x(s, g%tend, w), xr + 2.0_wp)
                            if (xb < tl_label_w .or. xa > xr) cycle
                            if (xb - xa < 2.0_wp) xb = xa + 2.0_wp
                            call painter%setPen(QPen(darker(color), 1.0_c_double))
                            call painter%setBrush(QColor(color%r, color%g, color%b, 200))
                            call painter%drawRect(xa, y + 4.0_wp, xb - xa, real(tl_row_h - 8, wp))
                            if (k == s%current .and. i == s%current_seg) then
                                call painter%setPen(QPen(c_fg, 2.5_c_double))
                                call painter%setBrush(QBrush(style=Qt_NoBrush))
                                call painter%drawRect(xa - 1.0_wp, y + 2.0_wp, xb - xa + 2.0_wp, real(tl_row_h - 4, wp))
                            end if
                        end associate
                    end do
                    call painter%setClipping(.false.)
                end associate
                call painter%setPen(QPen(c_grid, 1.0_c_double))
                call painter%drawLine(0.0_wp, y + tl_row_h - 0.5_wp, real(w, wp), y + tl_row_h - 0.5_wp)
            end do
        end select
    end subroutine on_paint_timeline

    !> `a` if `cond`, else `b` (strings of any lengths).
    pure function pick(cond, a, b) result(s)
        logical, intent(in) :: cond
        character(len=*), intent(in) :: a, b
        character(len=:), allocatable :: s
        if (cond) then
            s = a
        else
            s = b
        end if
    end function pick

    !> A darker shade of a color.
    pure function darker(c) result(d)
        type(QColor), intent(in) :: c
        type(QColor) :: d
        d = QColor(c%r*3/5, c%g*3/5, c%b*3/5)
    end function darker

    !> The kernel and segment under pixel (x, y) of the timeline (0 if none).
    subroutine timeline_hit(s, x, y, w, k, i)
        type(app_t), intent(in) :: s
        real(wp), intent(in) :: x, y
        integer, intent(in) :: w
        integer, intent(out) :: k, i
        integer :: r, j
        real(wp) :: xa, xb, best, d
        k = 0
        i = 0
        if (y < tl_axis_h) return
        r = int((y - tl_axis_h)/tl_row_h) + 1
        if (r < 1 .or. r > s%nrows) return
        if (s%rows(r)%header) return
        best = 4.0_wp                      ! pixels of slack around thin bars
        associate (kk => s%kernels(s%rows(r)%k))
            do j = 1, kk%nseg
                if (kk%segs(j)%body /= s%rows(r)%body .or. .not. kk%segs(j)%et_valid) cycle
                xa = tl_x(s, kk%segs(j)%tbeg, w)
                xb = tl_x(s, kk%segs(j)%tend, w)
                d = max(0.0_wp, xa - x, x - xb)
                if (d < best) then
                    best = d
                    k = s%rows(r)%k
                    i = j
                end if
            end do
        end associate
    end subroutine timeline_hit

    subroutine on_timeline_press(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        integer :: k, i
        select type (s => data)
        type is (app_t)
            if (event%button() /= Qt_LeftButton) return
            call timeline_hit(s, event%x(), event%y(), s%timeline%width(), k, i)
            if (k > 0) then
                call select_segment(s, k, i)
            else if (event%x() > tl_label_w) then
                s%tl_dragging = .true.
                s%tl_drag_x = event%x()
                s%tl_drag_t0 = s%tl_t0
                s%tl_drag_t1 = s%tl_t1
                call s%timeline%setCursor(Qt_ClosedHandCursor)
            end if
        end select
    end subroutine on_timeline_press

    subroutine on_timeline_move(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        type(pepper_context), pointer :: ctx
        integer :: k, i, w
        real(wp) :: dt
        ctx => spice%context()
        select type (s => data)
        type is (app_t)
            w = s%timeline%width()
            if (s%tl_dragging) then
                dt = (event%x() - s%tl_drag_x)/max(1.0_wp, real(w - tl_label_w - 16, wp))*(s%tl_drag_t1 - s%tl_drag_t0)
                s%tl_t0 = s%tl_drag_t0 - dt
                s%tl_t1 = s%tl_drag_t1 - dt
                call clamp_timeline(s)
                call s%timeline%update()
                return
            end if
            call timeline_hit(s, event%x(), event%y(), w, k, i)
            if (k > 0) then
                associate (g => s%kernels(k)%segs(i))
                    call s%status%showMessage(s%kernels(k)%name//' #'//itoa(i)//'  '// &
                                              object_label(ctx, s%kernels(k), g)//'  '// &
                                              time_string(ctx, g%tbeg, s%time_mode)//'  to  '// &
                                              time_string(ctx, g%tend, s%time_mode)//'  ('// &
                                              duration_string(g%tend - g%tbeg)//')')
                end associate
            else if (event%x() > tl_label_w) then
                call s%status%showMessage(time_string(ctx, tl_time(s, event%x(), w), s%time_mode))
            end if
        end select
    end subroutine on_timeline_move

    subroutine on_timeline_release(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (event%button() /= Qt_LeftButton) return
            s%tl_dragging = .false.
            call s%timeline%unsetCursor()
        end select
    end subroutine on_timeline_release

    subroutine on_timeline_double(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (event%button() /= Qt_LeftButton) return
            call fit_timeline(s)
            call s%timeline%update()
        end select
    end subroutine on_timeline_double

    subroutine on_timeline_fit(data)
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            call fit_timeline(s)
            call s%timeline%update()
        end select
    end subroutine on_timeline_fit

    !> Zoom the timeline around the time under the mouse.
    subroutine on_timeline_wheel(event, data)
        type(QWheelEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        real(wp) :: tc, f
        select type (s => data)
        type is (app_t)
            if (event%angleDeltaY() == 0) return
            tc = tl_time(s, max(event%x(), real(tl_label_w, wp)), s%timeline%width())
            f = 0.85_wp**(event%angleDeltaY()/120.0_wp)
            if (f < 1.0_wp .and. (s%tl_t1 - s%tl_t0)*f < 1.0_wp) return     ! no closer than a second
            s%tl_t0 = tc - (tc - s%tl_t0)*f
            s%tl_t1 = tc + (s%tl_t1 - tc)*f
            call clamp_timeline(s)
            call s%timeline%update()
        end select
    end subroutine on_timeline_wheel

    ! ==================================================================
    ! plot of an SPK segment

    !> Sample the plotted segment's states over the plot's time window.
    subroutine sample_plot(s)
        type(app_t), intent(inout) :: s
        type(pepper_context), pointer :: ctx
        character(len=:), allocatable :: msg
        logical :: ok
        ctx => spice%context()
        if (s%plot_k < 1 .or. s%plot_k > s%nk) then
            call clear_plot(s)
            return
        end if
        associate (k => s%kernels(s%plot_k), g => s%kernels(s%plot_k)%segs(s%plot_i))
            call sample_states(spice, k, s%plot_i, s%pl_t0, s%pl_t1, s%plot_samples%value(), s%pt, s%px, ok, msg)
            if (.not. ok) then
                s%plot_msg = 'Could not evaluate the segment: '//msg
            else
                s%plot_msg = ''
            end if
            call s%plot_title%setText('<b>'//html_escape(body_name(ctx, g%body))//'</b> relative to <b>'// &
                                      html_escape(body_name(ctx, g%center))//'</b>, frame '// &
                                      html_escape(frame_name(ctx, g%frame))//' &nbsp; ('//k%name//' #'// &
                                      itoa(s%plot_i)//', type '//itoa(g%dtype)//')')
        end associate
        call s%plot%update()
    end subroutine sample_plot

    !> No plot.
    subroutine clear_plot(s)
        type(app_t), intent(inout) :: s
        s%plot_k = 0
        s%plot_i = 0
        deallocate (s%pt, s%px)
        allocate (s%pt(0), s%px(6, 0))
        s%plot_msg = 'Select an SPK segment to plot its states.'
        call s%plot_title%setText('')
        call s%plot%update()
    end subroutine clear_plot

    !> The values plotted against time in mode `mode` (1 or 3 series).
    subroutine series(s, mode, y, names)
        type(app_t), intent(in) :: s
        integer, intent(in) :: mode
        real(wp), allocatable, intent(out) :: y(:, :)
        character(len=16), allocatable, intent(out) :: names(:)
        integer :: n
        n = size(s%pt)
        select case (mode)
        case (plot_position)
            y = transpose(s%px(1:3, :))
            names = [character(len=16) :: 'x (km)', 'y (km)', 'z (km)']
        case (plot_velocity)
            y = transpose(s%px(4:6, :))
            names = [character(len=16) :: 'vx (km/s)', 'vy (km/s)', 'vz (km/s)']
        case (plot_speed)
            allocate (y(n, 1))
            y(:, 1) = norm2(s%px(4:6, :), dim=1)
            names = [character(len=16) :: 'speed (km/s)']
        case default
            allocate (y(n, 1))
            y(:, 1) = norm2(s%px(1:3, :), dim=1)
            names = [character(len=16) :: 'distance (km)']
        end select
    end subroutine series

    !> A tick value as text, with enough digits for the step.
    function tick_label(v, step) result(txt)
        real(wp), intent(in) :: v, step
        character(len=:), allocatable :: txt
        integer :: digits
        if (abs(v) < 1.0e-12_wp*step) then
            txt = '0'
        else if (abs(v) >= 1.0e7_wp .or. abs(v) < 1.0e-3_wp) then
            digits = max(1, min(8, int(log10(abs(v)/step)) + 2))
            txt = etoa(v, digits)
        else
            digits = max(0, min(8, -floor(log10(step) + 1.0e-9_wp)))
            if (digits == 0) then
                txt = itoa(nint(v))
                return
            end if
            txt = rtoa(v, '(F0.'//itoa(digits)//')')
            if (txt(1:1) == '.') txt = '0'//txt
            if (len(txt) > 1) then
                if (txt(1:2) == '-.') txt = '-0'//txt(2:)
            end if
        end if
    end function tick_label

    subroutine on_paint_plot(painter, data)
        type(QPainter), intent(inout) :: painter
        class(*), intent(inout), optional :: data
        integer :: w, h, mode
        call load_colors()
        select type (s => data)
        type is (app_t)
            w = painter%deviceWidth()
            h = painter%deviceHeight()
            call painter%setRenderHint(QPainter_Antialiasing)
            call painter%fillRect(0, 0, w, h, c_bg)
            call painter%setFont(QFont(pointSize=10.0_c_double))
            if (size(s%pt) < 2) then
                call painter%setPen(c_dim)
                call painter%drawText(0, 0, w, h, Qt_AlignCenter, s%plot_msg)
                return
            end if
            mode = s%plot_mode%currentIndex()
            if (mode >= plot_xy) then
                call paint_trajectory(s, painter, w, h, mode)
            else
                call paint_time_plot(s, painter, w, h, mode)
            end if
        end select
    end subroutine on_paint_plot

    !> Values against time.
    subroutine paint_time_plot(s, painter, w, h, mode)
        type(app_t), intent(inout) :: s
        type(QPainter), intent(inout) :: painter
        integer, intent(in) :: w, h, mode
        real(wp), allocatable :: y(:, :), xs(:), ys(:), ticks(:), vt(:)
        character(len=16), allocatable :: names(:)
        character(len=20), allocatable :: labels(:)
        real(wp) :: x0, x1, y0, y1, vmin, vmax, step, pad, lx
        integer :: i, j, n
        call series(s, mode, y, names)
        n = size(s%pt)
        x0 = 90.0_wp
        x1 = real(w, wp) - 20.0_wp
        y0 = 30.0_wp
        y1 = real(h, wp) - 40.0_wp
        s%pl_x0 = x0; s%pl_x1 = x1; s%pl_y0 = y0; s%pl_y1 = y1
        vmin = minval(y)
        vmax = maxval(y)
        pad = 0.05_wp*(vmax - vmin)
        if (pad <= 0.0_wp) pad = max(1.0e-6_wp, 0.05_wp*abs(vmax))
        vmin = vmin - pad
        vmax = vmax + pad

        ! grid, value labels
        call nice_ticks(vmin, vmax, max(2, int(y1 - y0)/50), vt, step)
        do i = 1, size(vt)
            call painter%setPen(QPen(c_grid, 1.0_c_double))
            call painter%drawLine(x0, py(vt(i)), x1, py(vt(i)))
            call painter%setPen(c_dim)
            call painter%drawText(0.0_wp, py(vt(i)) - 8.0_wp, x0 - 8.0_wp, 16.0_wp, ior(Qt_AlignRight, Qt_AlignVCenter), &
                                  tick_label(vt(i), step))
        end do
        ! time labels
        call time_ticks(s%pt(1), s%pt(n), max(2, int(x1 - x0)/110), ticks, labels)
        do i = 1, size(ticks)
            call painter%setPen(QPen(c_grid, 1.0_c_double))
            call painter%drawLine(px(ticks(i)), y0, px(ticks(i)), y1)
            call painter%setPen(c_dim)
            call painter%drawText(px(ticks(i)) - 60.0_wp, y1 + 4.0_wp, 120.0_wp, 18.0_wp, Qt_AlignHCenter, trim(labels(i)))
        end do
        call painter%setPen(QPen(c_dim))
        call painter%setBrush(QBrush(style=Qt_NoBrush))
        call painter%drawRect(x0, y0, x1 - x0, y1 - y0)
        call painter%drawText(x0, y1 + 20.0_wp, x1 - x0, 18.0_wp, Qt_AlignHCenter, 'TDB')

        ! the series
        xs = [(px(s%pt(j)), j=1, n)]
        do i = 1, size(y, 2)
            ys = [(py(y(j, i)), j=1, n)]
            call painter%setPen(QPen(merge(series_colors(min(i, 3)), QColor(40, 100, 210), size(y, 2) > 1), 1.5_c_double))
            call painter%drawPolyline(xs, ys)
        end do

        ! legend
        lx = x0 + 10.0_wp
        do i = 1, size(names)
            call painter%fillRect(lx, y0 - 18.0_wp, 12.0_wp, 4.0_wp, &
                                  merge(series_colors(min(i, 3)), QColor(40, 100, 210), size(names) > 1))
            call painter%setPen(c_fg)
            call painter%drawText(lx + 16.0_wp, y0 - 12.0_wp, trim(names(i)))
            lx = lx + 30.0_wp + painter%textWidth(trim(names(i)))
        end do

    contains

        pure real(wp) function px(t)
            real(wp), intent(in) :: t
            px = x0 + (t - s%pt(1))/(s%pt(n) - s%pt(1))*(x1 - x0)
        end function px

        pure real(wp) function py(v)
            real(wp), intent(in) :: v
            py = y1 - (v - vmin)/(vmax - vmin)*(y1 - y0)
        end function py

    end subroutine paint_time_plot

    !> The trajectory projected on a plane of the segment's frame, to scale.
    subroutine paint_trajectory(s, painter, w, h, mode)
        type(app_t), intent(inout) :: s
        type(QPainter), intent(inout) :: painter
        integer, intent(in) :: w, h, mode
        type(pepper_context), pointer :: ctx
        real(wp), allocatable :: a(:), b(:), xs(:), ys(:), ticks(:)
        real(wp) :: x0, x1, y0, y1, amin, amax, bmin, bmax, scale, ca, cb, step, half_a, half_b, ox, oy
        integer :: ia, ib, n, i
        character(len=1), parameter :: axes(3) = ['X', 'Y', 'Z']
        ctx => spice%context()
        select case (mode)
        case (plot_xz)
            ia = 1; ib = 3
        case (plot_yz)
            ia = 2; ib = 3
        case default
            ia = 1; ib = 2
        end select
        n = size(s%pt)
        a = s%px(ia, :)
        b = s%px(ib, :)
        x0 = 90.0_wp
        x1 = real(w, wp) - 20.0_wp
        y0 = 20.0_wp
        y1 = real(h, wp) - 40.0_wp
        s%pl_x0 = x0; s%pl_x1 = x1; s%pl_y0 = y0; s%pl_y1 = y1
        ! include the center (origin) and keep the aspect ratio
        amin = min(minval(a), 0.0_wp); amax = max(maxval(a), 0.0_wp)
        bmin = min(minval(b), 0.0_wp); bmax = max(maxval(b), 0.0_wp)
        ca = 0.5_wp*(amin + amax)
        cb = 0.5_wp*(bmin + bmax)
        scale = 0.95_wp*min((x1 - x0)/max(amax - amin, 1.0e-9_wp), (y1 - y0)/max(bmax - bmin, 1.0e-9_wp))
        half_a = 0.5_wp*(x1 - x0)/scale
        half_b = 0.5_wp*(y1 - y0)/scale

        call nice_ticks(ca - half_a, ca + half_a, max(2, int(x1 - x0)/90), ticks, step)
        do i = 1, size(ticks)
            call painter%setPen(QPen(c_grid, 1.0_c_double))
            call painter%drawLine(mx(ticks(i)), y0, mx(ticks(i)), y1)
            call painter%setPen(c_dim)
            call painter%drawText(mx(ticks(i)) - 50.0_wp, y1 + 4.0_wp, 100.0_wp, 18.0_wp, Qt_AlignHCenter, &
                                  tick_label(ticks(i), step))
        end do
        call nice_ticks(cb - half_b, cb + half_b, max(2, int(y1 - y0)/50), ticks, step)
        do i = 1, size(ticks)
            call painter%setPen(QPen(c_grid, 1.0_c_double))
            call painter%drawLine(x0, my(ticks(i)), x1, my(ticks(i)))
            call painter%setPen(c_dim)
            call painter%drawText(0.0_wp, my(ticks(i)) - 8.0_wp, x0 - 8.0_wp, 16.0_wp, &
                                  ior(Qt_AlignRight, Qt_AlignVCenter), tick_label(ticks(i), step))
        end do
        call painter%setPen(QPen(c_dim))
        call painter%setBrush(QBrush(style=Qt_NoBrush))
        call painter%drawRect(x0, y0, x1 - x0, y1 - y0)
        call painter%drawText(x0, y1 + 20.0_wp, x1 - x0, 18.0_wp, Qt_AlignHCenter, axes(ia)//' (km)')
        call painter%save()
        call painter%translate(14.0_wp, 0.5_wp*(y0 + y1))
        call painter%rotate(-90.0_c_double)
        call painter%drawText(-60.0_wp, -8.0_wp, 120.0_wp, 16.0_wp, Qt_AlignHCenter, axes(ib)//' (km)')
        call painter%restore()

        ! the path
        call painter%setClipRect(x0, y0, x1 - x0, y1 - y0)
        xs = [(mx(a(i)), i=1, n)]
        ys = [(my(b(i)), i=1, n)]
        call painter%setPen(QPen(QColor(40, 100, 210), 1.3_c_double))
        call painter%drawPolyline(xs, ys)
        ! center, start and end
        ox = mx(0.0_wp)
        oy = my(0.0_wp)
        call painter%setPen(QPen(c_fg, 1.0_c_double))
        call painter%setBrush(QColor(250, 200, 60))
        call painter%drawEllipse(ox - 5.0_wp, oy - 5.0_wp, 10.0_wp, 10.0_wp)
        call painter%drawText(ox + 8.0_wp, oy - 6.0_wp, body_name(ctx, s%kernels(s%plot_k)%segs(s%plot_i)%center))
        call painter%setBrush(QColor(46, 160, 90))
        call painter%drawEllipse(xs(1) - 4.0_wp, ys(1) - 4.0_wp, 8.0_wp, 8.0_wp)
        call painter%setBrush(QColor(200, 60, 70))
        call painter%drawEllipse(xs(n) - 4.0_wp, ys(n) - 4.0_wp, 8.0_wp, 8.0_wp)
        call painter%setClipping(.false.)
        call painter%setPen(c_dim)
        call painter%drawText(x0 + 8.0_wp, y0 + 16.0_wp, 'start (green) '//time_string(ctx, s%pt(1), s%time_mode))
        call painter%drawText(x0 + 8.0_wp, y0 + 32.0_wp, 'end (red)       '//time_string(ctx, s%pt(n), s%time_mode))

    contains

        pure real(wp) function mx(v)
            real(wp), intent(in) :: v
            mx = 0.5_wp*(x0 + x1) + (v - ca)*scale
        end function mx

        pure real(wp) function my(v)
            real(wp), intent(in) :: v
            my = 0.5_wp*(y0 + y1) - (v - cb)*scale
        end function my

    end subroutine paint_trajectory

    !> ET under pixel x of a time plot.
    pure real(wp) function plot_time(s, x) result(t)
        type(app_t), intent(in) :: s
        real(wp), intent(in) :: x
        integer :: n
        n = size(s%pt)
        t = s%pt(1) + (x - s%pl_x0)/max(1.0_wp, s%pl_x1 - s%pl_x0)*(s%pt(n) - s%pt(1))
    end function plot_time

    !> True if the plot shows values against time.
    logical function time_mode_plot(s)
        type(app_t), intent(inout) :: s
        time_mode_plot = size(s%pt) >= 2 .and. s%plot_mode%currentIndex() < plot_xy
    end function time_mode_plot

    subroutine on_plot_press(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (event%button() /= Qt_LeftButton .or. .not. time_mode_plot(s)) return
            s%pl_dragging = .true.
            s%pl_drag_x = event%x()
            s%pl_drag_t0 = s%pt(1)
            s%pl_drag_t1 = s%pt(size(s%pt))
            call s%plot%setCursor(Qt_ClosedHandCursor)
        end select
    end subroutine on_plot_press

    subroutine on_plot_move(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        type(pepper_context), pointer :: ctx
        real(wp) :: t, dt
        integer :: j, n
        character(len=:), allocatable :: msg
        ctx => spice%context()
        select type (s => data)
        type is (app_t)
            if (.not. time_mode_plot(s)) return
            n = size(s%pt)
            if (s%pl_dragging) then
                dt = (event%x() - s%pl_drag_x)/max(1.0_wp, s%pl_x1 - s%pl_x0)*(s%pl_drag_t1 - s%pl_drag_t0)
                call set_plot_window(s, s%pl_drag_t0 - dt, s%pl_drag_t1 - dt)
                return
            end if
            t = plot_time(s, event%x())
            j = max(1, min(n, nint((t - s%pt(1))/(s%pt(n) - s%pt(1))*(n - 1)) + 1))
            msg = time_string(ctx, s%pt(j), s%time_mode)//'   r = ('// &
                  rtoa(s%px(1, j), '(F0.3)')//', '//rtoa(s%px(2, j), '(F0.3)')//', '//rtoa(s%px(3, j), '(F0.3)')// &
                  ') km   |r| = '//rtoa(norm2(s%px(1:3, j)), '(F0.3)')//' km   |v| = '// &
                  rtoa(norm2(s%px(4:6, j)), '(F0.6)')//' km/s'
            call s%status%showMessage(msg)
        end select
    end subroutine on_plot_move

    subroutine on_plot_release(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (event%button() /= Qt_LeftButton) return
            s%pl_dragging = .false.
            call s%plot%unsetCursor()
        end select
    end subroutine on_plot_release

    subroutine on_plot_double(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (event%button() == Qt_LeftButton) call on_plot_fit(s)
        end select
    end subroutine on_plot_double

    !> Zoom the time window around the time under the mouse, and sample again.
    subroutine on_plot_wheel(event, data)
        type(QWheelEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        real(wp) :: tc, f, a, b
        select type (s => data)
        type is (app_t)
            if (.not. time_mode_plot(s) .or. event%angleDeltaY() == 0) return
            a = s%pt(1)
            b = s%pt(size(s%pt))
            tc = plot_time(s, max(s%pl_x0, min(s%pl_x1, event%x())))
            f = 0.8_wp**(event%angleDeltaY()/120.0_wp)
            if (f < 1.0_wp .and. (b - a)*f < 1.0e-3_wp) return
            call set_plot_window(s, tc - (tc - a)*f, tc + (b - tc)*f)
        end select
    end subroutine on_plot_wheel

    !> Plot over [a, b] (kept within the segment, same length if possible).
    subroutine set_plot_window(s, a, b)
        type(app_t), intent(inout) :: s
        real(wp), intent(in) :: a, b
        real(wp) :: t0, t1, len
        if (s%plot_k < 1) return
        associate (g => s%kernels(s%plot_k)%segs(s%plot_i))
            len = min(b - a, g%tend - g%tbeg)
            t0 = a
            t1 = a + len
            if (t0 < g%tbeg) then
                t0 = g%tbeg
                t1 = t0 + len
            end if
            if (t1 > g%tend) then
                t1 = g%tend
                t0 = t1 - len
            end if
            s%pl_t0 = t0
            s%pl_t1 = t1
        end associate
        call sample_plot(s)
    end subroutine set_plot_window

    subroutine on_plot_fit(data)
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (s%plot_k < 1) return
            s%pl_t0 = s%kernels(s%plot_k)%segs(s%plot_i)%tbeg
            s%pl_t1 = s%kernels(s%plot_k)%segs(s%plot_i)%tend
            call sample_plot(s)
        end select
    end subroutine on_plot_fit

    subroutine on_plot_mode(index, data)
        integer, intent(in) :: index
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            call s%plot%update()
        end select
    end subroutine on_plot_mode

    subroutine on_plot_samples(value, data)
        integer, intent(in) :: value
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (s%plot_k > 0) call sample_plot(s)
        end select
    end subroutine on_plot_samples

    ! ==================================================================
    ! other slots

    !> A kernel or one of its objects was selected in the list.
    subroutine on_file_item(item, data)
        type(QTreeWidgetItem), intent(in) :: item
        class(*), intent(inout), optional :: data
        character(len=:), allocatable :: tag
        integer :: body, ios
        select type (s => data)
        type is (app_t)
            if (s%updating .or. item%isNull()) return
            tag = item%stringData(1)          ! the object's code ('' on a kernel's row)
            if (len(tag) == 0) then
                call select_kernel(s, item%data(0), .false., 0)
            else
                read (tag, *, iostat=ios) body
                if (ios == 0) call select_kernel(s, item%data(0), .true., body)
            end if
        end select
    end subroutine on_file_item

    !> A segment was selected in the table.
    subroutine on_segment_item(item, data)
        type(QTreeWidgetItem), intent(in) :: item
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (s%updating .or. item%isNull() .or. s%current < 1) return
            s%current_seg = item%data(0)
            call show_segment(s)
        end select
    end subroutine on_segment_item

    !> A segment was double-clicked: plot it (SPK) or show it on the timeline.
    subroutine on_segment_double(item, column, data)
        type(QTreeWidgetItem), intent(in) :: item
        integer, intent(in) :: column
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (item%isNull() .or. s%current < 1) return
            if (can_sample(s%kernels(s%current), item%data(0))) then
                call s%tabs%setCurrentIndex(tab_plot)
            else
                call s%tabs%setCurrentIndex(tab_coverage)
            end if
        end select
    end subroutine on_segment_double

    !> File > Open.
    subroutine on_open(data)
        class(*), intent(inout), optional :: data
        type(qt_string), allocatable :: paths(:)
        select type (s => data)
        type is (app_t)
            paths = QFileDialog_getOpenFileNames('Open SPICE kernels', s%last_dir, kernel_filter, s%window)
            if (size(paths) > 0) call open_files(s, paths)
        end select
    end subroutine on_open

    !> File > Close kernel.
    subroutine on_close(data)
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (s%current < 1) return
            call close_index(s, s%current)
            if (s%nk > 0) s%current = min(max(1, s%current), s%nk)
            s%filtered = .false.
            s%tl_fit = .true.
            call refresh_all(s)
        end select
    end subroutine on_close

    !> File > Close all.
    subroutine on_close_all(data)
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            do while (s%nk > 0)
                call remove_index(s, s%nk)
            end do
            s%current = 0
            s%tl_fit = .true.
            call clear_plot(s)
            call refresh_all(s)
        end select
    end subroutine on_close_all

    !> The time system changed.
    subroutine on_time_mode(index, data)
        integer, intent(in) :: index
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            s%time_mode = index + 1
            if (s%current > 0) call select_kernel(s, s%current, s%filtered, s%filter_body)
            call s%plot%update()
        end select
    end subroutine on_time_mode

    !> Accept dragged files.
    subroutine on_drag_enter(event, data)
        type(QDropEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        if (event%hasUrls()) call event%acceptProposedAction()
    end subroutine on_drag_enter

    !> Open dropped files.
    subroutine on_drop(event, data)
        type(QDropEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (app_t)
            if (.not. event%hasUrls()) return
            call event%acceptProposedAction()
            call open_files(s, event%urls())
        end select
    end subroutine on_drop

    subroutine on_about(data)
        class(*), intent(inout), optional :: data
        integer :: answer
        select type (s => data)
        type is (app_t)
            answer = QMessageBox_information('About peppermill', &
                                             'peppermill: a viewer for SPICE kernels.'//new_line('a')//new_line('a')// &
                                             'Written in modern Fortran with PEPPER (kernels, times, states) and '// &
                                             'qt-fortran (the user interface).', parent=s%window)
        end select
    end subroutine on_about

    subroutine on_quit(data)
        class(*), intent(inout), optional :: data
        call QApplication_quit()
    end subroutine on_quit

    ! ==================================================================
    ! screenshots

    !> Save the window to `path` after `delay` ms, then quit.
    subroutine schedule_screenshot(s, path, delay)
        type(app_t), intent(inout) :: s
        character(len=*), intent(in) :: path
        integer, intent(in) :: delay
        s%screenshot = path
        s%quiet = .true.
        call QTimer_singleShot(delay, on_screenshot, s)
    end subroutine schedule_screenshot

    subroutine on_screenshot(data)
        class(*), intent(inout), optional :: data
        type(QPixmap) :: pix
        select type (s => data)
        type is (app_t)
            pix = s%window%grab()
            if (pix%save(s%screenshot)) then
                write (*, '(A)') 'saved '//s%screenshot
            else
                write (*, '(A)') 'could not save '//s%screenshot
            end if
            call pix%delete()
            call QApplication_quit()
        end select
    end subroutine on_screenshot

end module peppermill_app
