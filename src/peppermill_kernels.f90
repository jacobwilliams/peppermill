!> SPICE kernels as peppermill sees them: what a file is, its comments, its
!> segments (SPK, CK, binary PCK, DSK) and their coverage, read with PEPPER.
!>
!> Nothing here uses Qt, so the tests can check it directly.
module peppermill_kernels

    use pepper_module, only: pepper_instance, pepper_context, wp, ip
    use peppermill_text
    use iso_fortran_env, only: int64
    implicit none
    private

    !> Kinds of kernel.
    integer, parameter, public :: kind_spk = 1    !! SPK (ephemeris), DAF
    integer, parameter, public :: kind_ck = 2     !! CK (pointing), DAF
    integer, parameter, public :: kind_pck = 3    !! binary PCK (orientation), DAF
    integer, parameter, public :: kind_dsk = 4    !! DSK (shapes), DAS
    integer, parameter, public :: kind_text = 5   !! text kernel (LSK, FK, IK, SCLK, text PCK)
    integer, parameter, public :: kind_meta = 6   !! meta-kernel (lists other kernels)
    integer, parameter, public :: kind_other = 7  !! anything else (EK, other DAF/DAS)

    integer, parameter :: max_comment_bytes = 4*1024*1024  !! comments shown, at most
    integer, parameter :: max_text_bytes = 4*1024*1024     !! text kernels shown, at most
    integer, parameter :: dladsz = 8, dskdsz = 24              !! DLA and DSK descriptor sizes

    !> One segment (array) of a kernel. The meaning of `body`, `center` and
    !> `frame` depends on the kernel kind:
    !>
    !> | kind | body | center | frame |
    !> |------|------|--------|-------|
    !> | SPK  | target | center of motion | reference frame |
    !> | CK   | instrument | - | reference frame |
    !> | PCK  | frame class ID | - | reference frame |
    !> | DSK  | central body | surface ID | body-fixed frame |
    type, public :: segment_t
        integer :: index = 0              !! position in the file (1-based)
        character(len=40) :: name = ''    !! segment identifier
        integer :: body = 0
        integer :: center = 0
        integer :: frame = 0
        integer :: dtype = 0              !! data type
        integer :: baddr = 0              !! first DAF address of the data
        integer :: eaddr = 0              !! last DAF address of the data
        real(wp) :: raw_beg = 0.0_wp      !! start, as in the descriptor (CK: ticks)
        real(wp) :: raw_end = 0.0_wp      !! stop, as in the descriptor (CK: ticks)
        real(wp) :: tbeg = 0.0_wp         !! start, ET (valid if `et_valid`)
        real(wp) :: tend = 0.0_wp         !! stop, ET (valid if `et_valid`)
        logical :: et_valid = .true.      !! false for a CK without its SCLK kernel loaded
        logical :: avflag = .false.       !! CK: angular velocity present
        real(wp), allocatable :: summary(:)  !! packed DAF summary (descriptor)
        real(wp), allocatable :: dskdsc(:)   !! DSK descriptor
        integer(ip), allocatable :: dladsc(:)  !! DLA descriptor
    end type segment_t

    !> A kernel file.
    type, public :: kernel_t
        character(len=:), allocatable :: path      !! the file
        character(len=:), allocatable :: name      !! its name, without the folder
        character(len=:), allocatable :: comments  !! comment area (binary) or the text (text kernels)
        character(len=:), allocatable :: source    !! the meta-kernel that listed it ('' if none)
        character(len=8) :: arch = ''              !! architecture (GETFAT): DAF, DAS, KPL, ...
        character(len=8) :: ktype = ''             !! type (GETFAT): SPK, CK, PCK, DSK, LSK, ...
        integer :: kind = kind_other
        integer(int64) :: bytes = 0
        integer(ip) :: handle = 0                  !! DAF/DAS handle while open (0: not open)
        integer :: nd = 0, ni = 0                  !! DAF summary format
        character(len=60) :: ifname = ''           !! internal file name
        integer :: ncomment_lines = 0
        logical :: in_pool = .false.               !! loaded with FURNSH (text kernels)
        type(segment_t), allocatable :: segs(:)
        integer :: nseg = 0
    end type kernel_t

    public :: open_kernel, close_kernel, refresh_times
    public :: kind_label, type_label, segment_details, kernel_time_range
    public :: object_label, center_label, frame_label
    public :: merge_intervals, object_coverage
    public :: can_sample, sample_states

contains

    ! ------------------------------------------------------------------
    ! opening and closing

    !> Open `path` and read what it contains into `k`. Text kernels and
    !> meta-kernels are loaded into the kernel pool too (with `furnish`,
    !> the default), so leapseconds, frames and names become available.
    !> Returns false, with a message in `msg`, if the file can't be read.
    function open_kernel(spice, path, k, msg, furnish) result(ok)
        type(pepper_instance), target, intent(inout) :: spice
        character(len=*), intent(in) :: path
        type(kernel_t), intent(out) :: k
        character(len=:), allocatable, intent(out) :: msg
        logical, intent(in), optional :: furnish
        logical :: ok
        type(pepper_context), pointer :: ctx
        character(len=8) :: arch, ktype
        integer :: bytes
        logical :: exists, do_furnish

        ctx => spice%context()
        ok = .false.
        msg = ''
        do_furnish = .true.
        if (present(furnish)) do_furnish = furnish
        k%path = trim(path)
        k%name = basename(k%path)
        k%comments = ''
        k%source = ''
        allocate (k%segs(0))

        inquire (file=k%path, exist=exists, size=bytes)
        if (.not. exists) then
            msg = 'No such file: '//k%path
            return
        end if
        k%bytes = int(bytes, int64)

        call ctx%getfat(k%path, arch, ktype)
        if (failed_with(ctx, msg)) return
        k%arch = arch
        k%ktype = ktype

        select case (trim(arch))
        case ('DAF')
            ok = read_daf(ctx, k, msg)
        case ('DAS')
            ok = read_das(ctx, k, msg)
        case ('KPL')
            ok = read_text(spice, k, msg, do_furnish)
        case ('?')
            msg = k%name//': not a SPICE kernel (unknown file architecture)'
        case default
            k%kind = kind_other
            ok = .true.
        end select
        if (ok) call refresh_times(spice, k)
    end function open_kernel

    !> True (with the message, and the error cleared) if the last call failed.
    function failed_with(ctx, msg) result(f)
        type(pepper_context), intent(inout) :: ctx
        character(len=:), allocatable, intent(inout) :: msg
        logical :: f
        character(len=1840) :: long
        character(len=48) :: short
        f = ctx%failed()
        if (.not. f) return
        call ctx%getmsg('SHORT', short)
        call ctx%getmsg('LONG', long)
        msg = trim(short)//' '//trim(long)
        call ctx%reset()
    end function failed_with

    !> Read a DAF: SPK, CK, binary PCK (or another DAF).
    function read_daf(ctx, k, msg) result(ok)
        type(pepper_context), intent(inout) :: ctx
        type(kernel_t), intent(inout) :: k
        character(len=:), allocatable, intent(inout) :: msg
        logical :: ok
        integer(ip) :: nd, ni, fward, bward, free
        real(wp), allocatable :: sum(:), dc(:)
        integer(ip), allocatable :: ic(:)
        type(segment_t), allocatable :: grown(:)
        character(len=1000) :: name
        logical :: found
        integer :: n

        ok = .false.
        select case (trim(k%ktype))
        case ('SPK')
            k%kind = kind_spk
        case ('CK')
            k%kind = kind_ck
        case ('PCK')
            k%kind = kind_pck
        case default
            k%kind = kind_other
        end select

        call ctx%dafopr(k%path, k%handle)
        if (failed_with(ctx, msg)) then
            k%handle = 0
            return
        end if
        call ctx%dafrfr(k%handle, nd, ni, k%ifname, fward, bward, free)
        if (failed_with(ctx, msg)) return
        k%nd = nd
        k%ni = ni
        call read_comments(ctx, k, .true.)
        if (failed_with(ctx, msg)) return

        allocate (sum(nd + (ni + 1)/2), dc(nd), ic(ni))
        deallocate (k%segs)
        allocate (k%segs(16))
        n = 0
        call ctx%dafbfs(k%handle)
        if (failed_with(ctx, msg)) return
        do
            call ctx%daffna(found)
            if (failed_with(ctx, msg)) return
            if (.not. found) exit
            call ctx%dafgs(sum)
            call ctx%dafgn(name)
            if (failed_with(ctx, msg)) return
            call ctx%dafus(sum, nd, ni, dc, ic)
            if (n == size(k%segs)) then
                allocate (grown(2*n))
                grown(1:n) = k%segs(1:n)
                call move_alloc(grown, k%segs)
            end if
            n = n + 1
            associate (s => k%segs(n))
                s%index = n
                s%name = name(1:40)
                s%summary = sum
                if (nd >= 2) then
                    s%raw_beg = dc(1)
                    s%raw_end = dc(2)
                end if
                select case (k%kind)
                case (kind_spk)       ! target, center, frame, type, begin, end
                    s%body = ic(1)
                    s%center = ic(2)
                    s%frame = ic(3)
                    s%dtype = ic(4)
                    s%baddr = ic(5)
                    s%eaddr = ic(6)
                case (kind_ck)        ! instrument, frame, type, angular velocity flag, begin, end
                    s%body = ic(1)
                    s%frame = ic(2)
                    s%dtype = ic(3)
                    s%avflag = ic(4) == 1
                    s%baddr = ic(5)
                    s%eaddr = ic(6)
                    s%et_valid = .false.
                case (kind_pck)       ! frame class ID, frame, type, begin, end
                    s%body = ic(1)
                    s%frame = ic(2)
                    s%dtype = ic(3)
                    s%baddr = ic(4)
                    s%eaddr = ic(5)
                case default          ! unknown DAF: the last two integers are the addresses
                    if (ni >= 2) then
                        s%baddr = ic(ni - 1)
                        s%eaddr = ic(ni)
                    end if
                    s%et_valid = .false.
                end select
                s%tbeg = s%raw_beg
                s%tend = s%raw_end
            end associate
        end do
        k%nseg = n
        ok = .true.
    end function read_daf

    !> Read a DAS file: DSK segments (other DAS files: comments only).
    function read_das(ctx, k, msg) result(ok)
        type(pepper_context), intent(inout) :: ctx
        type(kernel_t), intent(inout) :: k
        character(len=:), allocatable, intent(inout) :: msg
        logical :: ok
        integer(ip) :: dladsc(dladsz), next(dladsz)
        real(wp) :: dskdsc(dskdsz)
        type(segment_t), allocatable :: grown(:)
        logical :: found
        integer :: n

        ok = .false.
        k%kind = merge(kind_dsk, kind_other, trim(k%ktype) == 'DSK')
        call ctx%dasopr(k%path, k%handle)
        if (failed_with(ctx, msg)) then
            k%handle = 0
            return
        end if
        call read_comments(ctx, k, .false.)
        if (failed_with(ctx, msg)) return
        if (k%kind /= kind_dsk) then
            ok = .true.
            return
        end if

        deallocate (k%segs)
        allocate (k%segs(8))
        n = 0
        call ctx%dlabfs(k%handle, dladsc, found)
        if (failed_with(ctx, msg)) return
        do while (found)
            call ctx%dskgd(k%handle, dladsc, dskdsc)
            if (failed_with(ctx, msg)) return
            if (n == size(k%segs)) then
                allocate (grown(2*n))
                grown(1:n) = k%segs(1:n)
                call move_alloc(grown, k%segs)
            end if
            n = n + 1
            associate (s => k%segs(n))
                s%index = n
                s%name = 'Surface '//itoa(nint(dskdsc(1)))
                s%center = nint(dskdsc(1))      ! surface ID
                s%body = nint(dskdsc(2))        ! central body
                s%dtype = nint(dskdsc(4))
                s%frame = nint(dskdsc(5))
                s%raw_beg = dskdsc(23)
                s%raw_end = dskdsc(24)
                s%tbeg = dskdsc(23)
                s%tend = dskdsc(24)
                s%dskdsc = dskdsc
                s%dladsc = dladsc
            end associate
            call ctx%dlafns(k%handle, dladsc, next, found)
            if (failed_with(ctx, msg)) return
            dladsc = next
        end do
        k%nseg = n
        ok = .true.
    end function read_das

    !> Read the comment area of an open DAF (`daf`) or DAS file.
    subroutine read_comments(ctx, k, daf)
        type(pepper_context), intent(inout) :: ctx
        type(kernel_t), intent(inout) :: k
        logical, intent(in) :: daf
        integer, parameter :: bufsiz = 200
        character(len=1000) :: buffer(bufsiz)
        character(len=:), allocatable :: text
        integer(ip) :: n
        integer :: i, used, need
        logical :: done

        allocate (character(len=65536) :: text)
        used = 0
        k%ncomment_lines = 0
        do
            if (daf) then
                call ctx%dafec(k%handle, int(bufsiz, ip), n, buffer, done)
            else
                call ctx%dasec(k%handle, int(bufsiz, ip), n, buffer, done)
            end if
            if (ctx%failed()) return
            do i = 1, n
                need = used + len_trim(buffer(i)) + 1
                if (need > max_comment_bytes) then
                    done = .true.
                    exit
                end if
                if (need > len(text)) call grow(text, max(2*len(text), need))
                text(used + 1:need) = trim(buffer(i))//new_line('a')
                used = need
            end do
            k%ncomment_lines = k%ncomment_lines + int(n)
            if (done .or. n == 0) exit
        end do
        k%comments = text(1:used)
    end subroutine read_comments

    !> Make `text` longer, keeping its contents.
    subroutine grow(text, n)
        character(len=:), allocatable, intent(inout) :: text
        integer, intent(in) :: n
        character(len=:), allocatable :: bigger
        allocate (character(len=n) :: bigger)
        bigger(1:len(text)) = text
        call move_alloc(bigger, text)
    end subroutine grow

    !> A text kernel or meta-kernel: its text, and (with `furnish`) load it.
    function read_text(spice, k, msg, furnish) result(ok)
        type(pepper_instance), target, intent(inout) :: spice
        type(kernel_t), intent(inout) :: k
        character(len=:), allocatable, intent(inout) :: msg
        logical, intent(in) :: furnish
        logical :: ok
        type(pepper_context), pointer :: ctx
        integer :: u, ios, n

        ctx => spice%context()
        ok = .false.
        k%kind = merge(kind_meta, kind_text, trim(k%ktype) == 'MK')
        open (newunit=u, file=k%path, access='stream', form='unformatted', action='read', status='old', iostat=ios)
        if (ios /= 0) then
            msg = 'Cannot read '//k%path
            return
        end if
        n = int(min(k%bytes, int(max_text_bytes, int64)))
        deallocate (k%comments)
        allocate (character(len=n) :: k%comments)
        read (u, iostat=ios) k%comments
        close (u)
        call remove_cr(k%comments)
        k%ncomment_lines = count_lines(k%comments)
        if (furnish) then
            call spice%furnsh(k%path)
            if (failed_with(ctx, msg)) return
            k%in_pool = .true.
        end if
        ok = .true.
    end function read_text

    !> Remove carriage returns (CRLF files) in place, keeping the length used.
    subroutine remove_cr(text)
        character(len=:), allocatable, intent(inout) :: text
        integer :: i, j
        j = 0
        do i = 1, len(text)
            if (text(i:i) == achar(13)) cycle
            j = j + 1
            text(j:j) = text(i:i)
        end do
        text = text(1:j)
    end subroutine remove_cr

    !> The number of lines of `text`.
    pure integer function count_lines(text) result(n)
        character(len=*), intent(in) :: text
        integer :: i
        n = 0
        do i = 1, len(text)
            if (text(i:i) == new_line('a')) n = n + 1
        end do
        if (len(text) > 0) then
            if (text(len(text):len(text)) /= new_line('a')) n = n + 1
        end if
    end function count_lines

    !> Close the kernel's file and unload it from the pool.
    subroutine close_kernel(spice, k)
        type(pepper_instance), target, intent(inout) :: spice
        type(kernel_t), intent(inout) :: k
        type(pepper_context), pointer :: ctx
        ctx => spice%context()
        if (k%handle /= 0) then
            if (trim(k%arch) == 'DAF') then
                call ctx%dafcls(k%handle)
            else if (trim(k%arch) == 'DAS') then
                call ctx%dascls(k%handle)
            end if
            if (ctx%failed()) call ctx%reset()
            k%handle = 0
        end if
        if (k%in_pool) then
            call spice%unload(k%path)
            if (ctx%failed()) call ctx%reset()
            k%in_pool = .false.
        end if
    end subroutine close_kernel

    !> Convert the CK segments' ticks to ET, where the loaded SCLK (and
    !> leapseconds) kernels make it possible. Call again after loading
    !> text kernels.
    subroutine refresh_times(spice, k)
        type(pepper_instance), target, intent(inout) :: spice
        type(kernel_t), intent(inout) :: k
        type(pepper_context), pointer :: ctx
        integer :: i
        integer(ip) :: sc
        real(wp) :: t0, t1
        if (k%kind /= kind_ck) return
        ctx => spice%context()
        do i = 1, k%nseg
            associate (s => k%segs(i))
                sc = int(s%body/1000, ip)      ! the spacecraft of the instrument
                if (s%body > -1000) sc = int(s%body, ip)
                call ctx%sct2e(sc, s%raw_beg, t0)
                if (.not. ctx%failed()) call ctx%sct2e(sc, s%raw_end, t1)
                if (ctx%failed()) then
                    call ctx%reset()
                    s%et_valid = .false.
                    s%tbeg = s%raw_beg
                    s%tend = s%raw_end
                else
                    s%et_valid = .true.
                    s%tbeg = t0
                    s%tend = t1
                end if
            end associate
        end do
    end subroutine refresh_times

    ! ------------------------------------------------------------------
    ! labels

    !> The kernel's kind, as shown.
    function kind_label(k) result(s)
        type(kernel_t), intent(in) :: k
        character(len=:), allocatable :: s
        select case (k%kind)
        case (kind_spk)
            s = 'SPK (ephemeris)'
        case (kind_ck)
            s = 'CK (pointing)'
        case (kind_pck)
            s = 'Binary PCK (orientation)'
        case (kind_dsk)
            s = 'DSK (shape)'
        case (kind_meta)
            s = 'Meta-kernel'
        case (kind_text)
            select case (trim(k%ktype))
            case ('LSK')
                s = 'Leapseconds kernel (text)'
            case ('FK')
                s = 'Frame kernel (text)'
            case ('IK')
                s = 'Instrument kernel (text)'
            case ('SCLK')
                s = 'Spacecraft clock kernel (text)'
            case ('PCK')
                s = 'Planetary constants kernel (text)'
            case default
                s = 'Text kernel ('//trim(k%ktype)//')'
            end select
        case default
            s = trim(k%arch)//'/'//trim(k%ktype)
        end select
    end function kind_label

    !> The name of data type `dtype` of a kernel of kind `kind`.
    function type_label(kind, dtype) result(s)
        integer, intent(in) :: kind, dtype
        character(len=:), allocatable :: s
        s = ''
        select case (kind)
        case (kind_spk)
            select case (dtype)
            case (1); s = 'Modified difference arrays'
            case (2); s = 'Chebyshev, position'
            case (3); s = 'Chebyshev, position and velocity'
            case (5); s = 'Discrete states, two-body propagation'
            case (8); s = 'Lagrange interpolation, equal steps'
            case (9); s = 'Lagrange interpolation, unequal steps'
            case (10); s = 'Space Command two-line elements'
            case (12); s = 'Hermite interpolation, equal steps'
            case (13); s = 'Hermite interpolation, unequal steps'
            case (14); s = 'Chebyshev, unequal steps'
            case (15); s = 'Precessing conic propagation'
            case (17); s = 'Equinoctial elements'
            case (18); s = 'ESOC/DDID Hermite/Lagrange interpolation'
            case (19); s = 'ESOC/DDID piecewise interpolation'
            case (20); s = 'Chebyshev, velocity'
            case (21); s = 'Extended modified difference arrays'
            end select
        case (kind_ck)
            select case (dtype)
            case (1); s = 'Discrete pointing'
            case (2); s = 'Continuous pointing, constant rates'
            case (3); s = 'Linear interpolation'
            case (4); s = 'Chebyshev polynomials'
            case (5); s = 'MEX/Rosetta polynomial interpolation'
            case (6); s = 'ESOC/DDID piecewise interpolation'
            end select
        case (kind_pck)
            select case (dtype)
            case (2); s = 'Chebyshev, angles'
            case (3); s = 'Chebyshev, angles and rates'
            case (20); s = 'Chebyshev, angular rates'
            end select
        case (kind_dsk)
            select case (dtype)
            case (2); s = 'Triangular plates'
            end select
        end select
        if (len(s) == 0) s = 'Type '//itoa(dtype)
    end function type_label

    !> The segment's object: SPK target, CK instrument, PCK frame, DSK body.
    function object_label(ctx, k, s) result(label)
        type(pepper_context), intent(inout) :: ctx
        type(kernel_t), intent(in) :: k
        type(segment_t), intent(in) :: s
        character(len=:), allocatable :: label
        select case (k%kind)
        case (kind_spk, kind_dsk)
            label = named(body_name(ctx, s%body), s%body)
        case (kind_pck)
            label = named(class_frame_name(ctx, s%body), s%body)
        case (kind_ck)
            label = named(body_name(ctx, s%body), s%body)
        case default
            label = itoa(s%body)
        end select
    end function object_label

    !> The segment's center (SPK), or surface (DSK); '' for others.
    function center_label(ctx, k, s) result(label)
        type(pepper_context), intent(inout) :: ctx
        type(kernel_t), intent(in) :: k
        type(segment_t), intent(in) :: s
        character(len=:), allocatable :: label
        select case (k%kind)
        case (kind_spk)
            label = named(body_name(ctx, s%center), s%center)
        case (kind_dsk)
            label = 'surface '//itoa(s%center)
        case default
            label = ''
        end select
    end function center_label

    !> The segment's reference frame.
    function frame_label(ctx, k, s) result(label)
        type(pepper_context), intent(inout) :: ctx
        type(kernel_t), intent(in) :: k
        type(segment_t), intent(in) :: s
        character(len=:), allocatable :: label
        if (k%kind == kind_other) then
            label = ''
        else
            label = frame_name(ctx, s%frame)
        end if
    end function frame_label

    !> 'NAME (code)', or just the code if there is no name.
    function named(name, code) result(s)
        character(len=*), intent(in) :: name
        integer, intent(in) :: code
        character(len=:), allocatable :: s
        if (name == itoa(code)) then
            s = name
        else
            s = name//' ('//itoa(code)//')'
        end if
    end function named

    ! ------------------------------------------------------------------
    ! coverage

    !> The earliest start and latest stop of the kernel's segments with ET
    !> times; `found` false if there are none.
    subroutine kernel_time_range(k, t0, t1, found)
        type(kernel_t), intent(in) :: k
        real(wp), intent(out) :: t0, t1
        logical, intent(out) :: found
        integer :: i
        t0 = huge(1.0_wp)
        t1 = -huge(1.0_wp)
        found = .false.
        do i = 1, k%nseg
            if (.not. k%segs(i)%et_valid) cycle
            t0 = min(t0, k%segs(i)%tbeg)
            t1 = max(t1, k%segs(i)%tend)
            found = .true.
        end do
    end subroutine kernel_time_range

    !> Merge intervals [a(i), b(i)] into a sorted union of disjoint intervals
    !> (as a SPICE window would hold them).
    subroutine merge_intervals(a, b, ua, ub, n)
        real(wp), intent(in) :: a(:), b(:)
        real(wp), allocatable, intent(out) :: ua(:), ub(:)
        integer, intent(out) :: n
        integer, allocatable :: order(:)
        integer :: i, j, m, tmp
        m = size(a)
        allocate (ua(m), ub(m), order(m))
        order = [(i, i=1, m)]
        do i = 2, m                       ! insertion sort by start (segment counts are small)
            tmp = order(i)
            j = i - 1
            do while (j >= 1)
                if (a(order(j)) <= a(tmp)) exit
                order(j + 1) = order(j)
                j = j - 1
            end do
            order(j + 1) = tmp
        end do
        n = 0
        do i = 1, m
            if (n > 0) then
                if (a(order(i)) <= ub(n)) then
                    ub(n) = max(ub(n), b(order(i)))
                    cycle
                end if
            end if
            n = n + 1
            ua(n) = a(order(i))
            ub(n) = b(order(i))
        end do
    end subroutine merge_intervals

    !> The coverage of object `body` in the kernel (merged intervals).
    subroutine object_coverage(k, body, ua, ub, n)
        type(kernel_t), intent(in) :: k
        integer, intent(in) :: body
        real(wp), allocatable, intent(out) :: ua(:), ub(:)
        integer, intent(out) :: n
        real(wp) :: a(k%nseg), b(k%nseg)
        integer :: i, m
        m = 0
        do i = 1, k%nseg
            if (k%segs(i)%body /= body .or. .not. k%segs(i)%et_valid) cycle
            m = m + 1
            a(m) = k%segs(i)%tbeg
            b(m) = k%segs(i)%tend
        end do
        call merge_intervals(a(1:m), b(1:m), ua, ub, n)
    end subroutine object_coverage

    ! ------------------------------------------------------------------
    ! segment contents

    !> A description of segment `i` of `k`: its descriptor and what its data
    !> type keeps at the end of the segment (record counts, degrees, ...).
    function segment_details(spice, k, i) result(text)
        type(pepper_instance), target, intent(inout) :: spice
        type(kernel_t), intent(in) :: k
        integer, intent(in) :: i
        character(len=:), allocatable :: text
        type(pepper_context), pointer :: ctx
        character(len=1), parameter :: nl = new_line('a')
        integer :: nwords

        ctx => spice%context()
        text = ''
        if (i < 1 .or. i > k%nseg) return
        associate (s => k%segs(i))
            call add('Segment', itoa(i)//' of '//itoa(k%nseg))
            if (k%kind /= kind_dsk) call add('Name', '"'//trim(s%name)//'"')
            select case (k%kind)
            case (kind_spk)
                call add('Target', object_label(ctx, k, s))
                call add('Center', center_label(ctx, k, s))
            case (kind_ck)
                call add('Instrument', object_label(ctx, k, s))
                call add('Angular velocity', merge('yes', 'no ', s%avflag))
            case (kind_pck)
                call add('Frame class ID', object_label(ctx, k, s))
            case (kind_dsk)
                call add('Body', object_label(ctx, k, s))
                call add('Surface', itoa(s%center))
            end select
            if (k%kind /= kind_other) then
                call add('Frame', frame_label(ctx, k, s))
                call add('Data type', itoa(s%dtype)//': '//type_label(k%kind, s%dtype))
            end if
            if (s%et_valid) then
                call add_time('Start', s%tbeg)
                call add_time('Stop', s%tend)
                call add('Duration', duration_string(s%tend - s%tbeg))
            end if
            if (k%kind == kind_ck) then
                call add('Start (ticks)', rtoa(s%raw_beg, '(F0.3)'))
                call add('Stop (ticks)', rtoa(s%raw_end, '(F0.3)'))
                if (.not. s%et_valid) call add('', '(load the SCLK and leapseconds kernels for times)')
            end if
            if (k%kind == kind_dsk) then
                call dsk_details(s)
            else if (s%eaddr >= s%baddr .and. s%baddr > 0) then
                nwords = s%eaddr - s%baddr + 1
                call add('Addresses', itoa(s%baddr)//' to '//itoa(s%eaddr))
                call add('Size', itoa(nwords)//' doubles ('//human_bytes(8_int64*nwords)//')')
                call type_details(s)
            end if
        end associate

    contains

        !> Append a 'label: value' line.
        subroutine add(label, value)
            character(len=*), intent(in) :: label, value
            character(len=20) :: col
            col = label
            if (len(label) > 0) col = label//':'
            text = text//col//value//nl
        end subroutine add

        !> An epoch in UTC (if a leapseconds kernel is loaded), TDB and ET.
        subroutine add_time(label, et)
            character(len=*), intent(in) :: label
            real(wp), intent(in) :: et
            character(len=:), allocatable :: utc, tdb
            utc = time_string(ctx, et, time_utc)
            tdb = time_string(ctx, et, time_tdb)
            if (utc /= tdb) then
                call add(label, utc)
                call add('', tdb//'  ET '//rtoa(et, '(F0.3)'))
            else
                call add(label, tdb//'  ET '//rtoa(et, '(F0.3)'))
            end if
        end subroutine add_time

        !> The last `n` words of the segment's data (ok false if unreadable).
        subroutine tail(s, n, words, ok)
            type(segment_t), intent(in) :: s
            integer, intent(in) :: n
            real(wp), intent(out) :: words(n)
            logical, intent(out) :: ok
            ok = s%eaddr - s%baddr + 1 >= n
            if (.not. ok) return
            call ctx%dafgda(k%handle, int(s%eaddr - n + 1, ip), int(s%eaddr, ip), words)
            ok = .not. ctx%failed()
            if (.not. ok) call ctx%reset()
        end subroutine tail

        !> What the data type keeps in its directory at the segment's end.
        subroutine type_details(s)
            type(segment_t), intent(in) :: s
            real(wp) :: w(7)
            logical :: ok
            integer :: ncomp
            if (k%kind == kind_spk) then
                select case (s%dtype)
                case (1, 21)
                    call tail(s, 1, w, ok)
                    if (ok) call add('Records', itoa(nint(w(1))))
                case (2, 3)
                    call tail(s, 4, w, ok)
                    if (.not. ok) return
                    ncomp = merge(3, 6, s%dtype == 2)
                    call chebyshev(w, ncomp)
                case (5)
                    call tail(s, 2, w, ok)
                    if (.not. ok) return
                    call add('GM', rtoa(w(1), '(ES16.9)')//' km^3/s^2')
                    call add('States', itoa(nint(w(2))))
                case (8, 12)
                    call tail(s, 4, w, ok)
                    if (.not. ok) return
                    call add('First epoch', time_string(ctx, w(1), time_tdb))
                    call add('Step', duration_string(w(2)))
                    if (s%dtype == 8) then
                        call add('Degree', itoa(nint(w(3))))
                    else
                        call add('Window size', itoa(nint(w(3)) + 1))
                    end if
                    call add('States', itoa(nint(w(4))))
                case (9, 13)
                    call tail(s, 2, w, ok)
                    if (.not. ok) return
                    if (s%dtype == 9) then
                        call add('Degree', itoa(nint(w(1))))
                    else
                        call add('Window size', itoa(nint(w(1)) + 1))
                    end if
                    call add('States', itoa(nint(w(2))))
                    if (nint(w(2)) > 1) call add('Mean step', duration_string((s%raw_end - s%raw_beg)/(w(2) - 1)))
                case (18)
                    call tail(s, 3, w, ok)
                    if (.not. ok) return
                    call add('Subtype', itoa(nint(w(1)))//merge(' (Hermite) ', ' (Lagrange)', nint(w(1)) == 0))
                    call add('Window size', itoa(nint(w(2))))
                    call add('Packets', itoa(nint(w(3))))
                case (20)
                    call tail(s, 7, w, ok)
                    if (.not. ok) return
                    call add('Distance unit', rtoa(w(1), '(G0.10)')//' km')
                    call add('Time unit', rtoa(w(2), '(G0.10)')//' s')
                    call add('Record length', duration_string(w(5)*w(2)))
                    call add('Record size', itoa(nint(w(6)))//' doubles')
                    call add('Records', itoa(nint(w(7))))
                    call add('Degree', itoa((nint(w(6)) - 3)/3 - 1))
                end select
            else if (k%kind == kind_pck) then
                select case (s%dtype)
                case (2, 3)
                    call tail(s, 4, w, ok)
                    if (.not. ok) return
                    ncomp = merge(3, 6, s%dtype == 2)
                    call chebyshev(w, ncomp)
                end select
            end if
        end subroutine type_details

        !> Types 2 and 3: INIT, INTLEN, RSIZE, N.
        subroutine chebyshev(w, ncomp)
            real(wp), intent(in) :: w(4)
            integer, intent(in) :: ncomp
            call add('Records', itoa(nint(w(4))))
            call add('Record length', duration_string(w(2)))
            call add('Record size', itoa(nint(w(3)))//' doubles')
            call add('Degree', itoa((nint(w(3)) - 2)/ncomp - 1))
            call add('First record', time_string(ctx, w(1), time_tdb))
        end subroutine chebyshev

        !> A DSK segment's descriptor.
        subroutine dsk_details(s)
            type(segment_t), intent(in) :: s
            character(len=:), allocatable :: sys, u1, u2, u3
            real(wp) :: f
            associate (d => s%dskdsc)
                call add('Data class', itoa(nint(d(3)))// &
                         trim(merge(' (single-valued surface)', ' (general surface)      ', nint(d(3)) == 1)))
                f = 1.0_wp
                u3 = ' km'
                select case (nint(d(6)))
                case (1)
                    sys = 'latitudinal'
                    u1 = ' deg'; u2 = ' deg'; f = 45.0_wp/atan(1.0_wp)
                case (2)
                    sys = 'cylindrical'
                    u1 = ' km'; u2 = ' deg'; f = 45.0_wp/atan(1.0_wp)
                case (3)
                    sys = 'rectangular'
                    u1 = ' km'; u2 = ' km'
                case (4)
                    sys = 'planetodetic'
                    u1 = ' deg'; u2 = ' deg'; f = 45.0_wp/atan(1.0_wp)
                case default
                    sys = itoa(nint(d(6)))
                    u1 = ''; u2 = ''; u3 = ''
                end select
                call add('Coordinates', sys)
                if (nint(d(6)) == 2) then        ! cylindrical: radius, longitude, z
                    call add('Coordinate 1', rtoa(d(17), '(F0.4)')//' to '//rtoa(d(18), '(F0.4)')//u1)
                    call add('Coordinate 2', rtoa(d(19)*f, '(F0.4)')//' to '//rtoa(d(20)*f, '(F0.4)')//u2)
                else
                    call add('Coordinate 1', rtoa(d(17)*merge(f, 1.0_wp, nint(d(6)) /= 3), '(F0.4)')//' to '// &
                             rtoa(d(18)*merge(f, 1.0_wp, nint(d(6)) /= 3), '(F0.4)')//u1)
                    call add('Coordinate 2', rtoa(d(19)*merge(f, 1.0_wp, nint(d(6)) /= 3), '(F0.4)')//' to '// &
                             rtoa(d(20)*merge(f, 1.0_wp, nint(d(6)) /= 3), '(F0.4)')//u2)
                end if
                call add('Coordinate 3', rtoa(d(21), '(F0.4)')//' to '//rtoa(d(22), '(F0.4)')//u3)
            end associate
        end subroutine dsk_details

    end function segment_details

    !> True if states of segment `i` can be sampled (SPK segments).
    pure logical function can_sample(k, i)
        type(kernel_t), intent(in) :: k
        integer, intent(in) :: i
        can_sample = k%kind == kind_spk .and. k%handle /= 0 .and. i >= 1 .and. i <= k%nseg
    end function can_sample

    !> States (km, km/s, relative to the segment's center, in its frame) of
    !> SPK segment `i` at `n` epochs evenly spaced over [t0, t1] (clipped to
    !> the segment). `ok` false, with `msg`, if PEPPER could not evaluate it.
    subroutine sample_states(spice, k, i, t0, t1, n, t, states, ok, msg)
        type(pepper_instance), target, intent(inout) :: spice
        type(kernel_t), intent(in) :: k
        integer, intent(in) :: i, n
        real(wp), intent(in) :: t0, t1
        real(wp), allocatable, intent(out) :: t(:), states(:, :)
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: msg
        type(pepper_context), pointer :: ctx
        real(wp) :: a, b, descr(5)
        integer(ip) :: ref, center
        integer :: j
        ctx => spice%context()
        ok = .false.
        msg = ''
        allocate (t(0), states(6, 0))
        if (.not. can_sample(k, i) .or. n < 2) return
        associate (s => k%segs(i))
            a = max(t0, s%tbeg)
            b = min(t1, s%tend)
            if (b <= a) return
            descr = s%summary(1:5)
            deallocate (t, states)
            allocate (t(n), states(6, n))
            do j = 1, n
                t(j) = a + (b - a)*real(j - 1, wp)/real(n - 1, wp)
                if (j == n) t(j) = b
                call ctx%spkpvn(k%handle, descr, t(j), ref, states(:, j), center)
                if (failed_with(ctx, msg)) then
                    t = t(1:j - 1)
                    states = states(:, 1:j - 1)
                    return
                end if
            end do
        end associate
        ok = .true.
    end subroutine sample_states

end module peppermill_kernels
