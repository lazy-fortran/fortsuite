program history
    !! history DATA FOLDER: figures and numbers of the report on correctness over time, from the counts in DATA.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortplot, only: wp, figure, plot, xlabel, ylabel, title, legend, savefig, xlim, ylim, grid
    implicit none
    integer, parameter :: MOST = 1000
    real(wp), parameter :: BLUE(3) = [0.0_wp, 0.447_wp, 0.698_wp], ORANGE(3) = [0.835_wp, 0.369_wp, 0.0_wp], &
                           GREEN(3) = [0.0_wp, 0.620_wp, 0.451_wp]
    character(8) :: suite(MOST)
    character(3) :: compiler(MOST)
    real(wp) :: day(MOST), share(MOST), right(MOST), programs(MOST)
    integer :: n, unit
    character(256) :: data_file, folder

    call get_command_argument(1, data_file)
    call get_command_argument(2, folder)
    call read_counts()
    call draw_all()
    call draw_new()
    call draw_fujitsu()
    open (newunit=unit, file=trim(folder)//'/facts.typ', status='replace', action='write')
    call write_pace('old', 'gcc     ')
    call write_pace('old', 'lfortran')
    call write_pace('new', 'gcc     ')
    call write_pace('new', 'lfortran')
    call write_level('gcc     ')
    call write_level('lfortran')
    close (unit)

contains

    subroutine read_counts()
        character(200) :: line
        character(16) :: time
        integer :: input, status
        open (newunit=input, file=trim(data_file), status='old', action='read')
        n = 0
        do
            read (input, '(a)', iostat=status) line
            if (status /= 0) exit
            if (line(1:1) == '#' .or. line == '') cycle
            n = n + 1
            read (line, *) time, compiler(n), suite(n), right(n), programs(n)
            day(n) = day_of(time)
            share(n) = 100*right(n)/programs(n)
        end do
        close (input)
    end subroutine read_counts

    pure function day_of(time) result(day)
        !! Days since the first of January 2026, 0:00 UTC. 2026-12-28T04:58
        character(16), intent(in) :: time
        real(wp) :: day
        integer :: year, month, date, hour, minute, k
        integer, parameter :: DAYS(12) = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
        read (time, '(i4, 4(1x, i2))') year, month, date, hour, minute
        k = 365*(year - 2026) + sum(DAYS(:month - 1)) + date - 1
        day = k + hour/24.0_wp + minute/1440.0_wp
    end function day_of

    subroutine curve(which, of, name, colour, style, sign, from, scale)
        character(*), intent(in) :: which, of, name, style, sign
        real(wp), intent(in) :: colour(3), from, scale
        logical :: chosen(MOST)
        chosen(:n) = compiler(:n) == which .and. suite(:n) == of
        call plot(scale*(pack(day(:n), chosen(:n)) - from), pack(share(:n), chosen(:n)), label=name, color=colour, &
            linestyle=style, linewidth=1.8_wp, marker=sign, markersize=6.0_wp)
    end subroutine curve

    subroutine draw_all()
        call figure(figsize=[8.0_wp, 4.2_wp])
        call curve('old', 'lfortran', 'old ffc, LFortran suite', BLUE, '--', 's', 181.0_wp, 1.0_wp)
        call curve('old', 'gcc', 'old ffc, gfortran suite', ORANGE, '--', 'o', 181.0_wp, 1.0_wp)
        call curve('new', 'lfortran', 'new ffc, LFortran suite', BLUE, '-', 's', 181.0_wp, 1.0_wp)
        call curve('new', 'gcc', 'new ffc, gfortran suite', ORANGE, '-', 'o', 181.0_wp, 1.0_wp)
        call xlim(0.0_wp, 190.0_wp)
        call ylim(0.0_wp, 100.0_wp)
        call xlabel('days since 1 July 2026')
        call ylabel('programs with the right result (%)')
        call legend('upper left')
        call savefig(trim(folder)//'/all.png')
    end subroutine draw_all

    subroutine draw_new()
        real(wp) :: start
        start = day_of('2026-12-27T00:00')
        call figure(figsize=[8.0_wp, 4.2_wp])
        call curve('new', 'lfortran', 'LFortran suite', BLUE, '-', 's', start, 24.0_wp)
        call curve('new', 'gcc', 'gfortran suite', ORANGE, '-', 'o', start, 24.0_wp)
        call curve('new', 'fujitsu', 'Fujitsu suite', GREEN, '-', '^', start, 24.0_wp)
        call xlim(18.0_wp, 24*(maxval(day(:n)) - start) + 2)
        call ylim(50.0_wp, 101.0_wp)
        call xlabel('hours since 27 December, 0:00 UTC')
        call ylabel('programs with the right result (%)')
        call legend('lower right')
        call savefig(trim(folder)//'/new.png')
    end subroutine draw_new

    subroutine draw_fujitsu()
        !! The programs that are not right. The share is near 100 % from the first count.
        real(wp) :: start
        logical :: chosen(MOST)
        start = day_of('2026-12-31T00:00')
        chosen(:n) = compiler(:n) == 'new' .and. suite(:n) == 'fujitsu'
        call figure(figsize=[8.0_wp, 4.2_wp])
        call plot(24*(pack(day(:n), chosen(:n)) - start), pack(programs(:n) - right(:n), chosen(:n)), label='Fujitsu suite', &
            color=GREEN, linestyle='-', linewidth=1.8_wp, marker='^', markersize=6.0_wp)
        call ylim(0.0_wp, 3600.0_wp)
        call xlabel('hours since 31 December, 0:00 UTC')
        call ylabel('open programs')
        call savefig(trim(folder)//'/fujitsu.png')
    end subroutine draw_fujitsu

    subroutine write_pace(which, of)
        !! From the first count to the last one.
        character(*), intent(in) :: which, of
        integer :: i, first, last
        character(20) :: name
        first = 0
        do i = 1, n
            if (compiler(i) /= which .or. suite(i) /= of) cycle
            if (first == 0) first = i
            last = i
        end do
        name = which//'_'//trim(of)
        write (unit, '(3a, f0.1, a, f0.1, a, f0.2, a, i0, a, i0, a, i0, a)') '#let ', trim(name), ' = (from: ', share(first), &
            ', to: ', share(last), ', days: ', day(last) - day(first), ', right: ', nint(right(last)), ', programs: ', &
            nint(programs(last)), ', gained: ', nint(right(last) - right(first)), ')'
        write (unit, '(3a, f0.3)') '#let ', trim(name), '_points_a_day = ', (share(last) - share(first))/(day(last) - day(first))
    end subroutine write_pace

    subroutine write_level(of)
        !! The share s of programs that are not right falls as s = a + b*exp(-t/c). Posterior on a grid with flat priors for a, b and
        !! log c, and errors of 0.7 points, the size of the jumps when rules for counting changed.
        character(*), intent(in) :: of
        integer, parameter :: LEVELS = 300, TIMES = 200, HEIGHTS = 200
        real(wp), parameter :: ERROR = 0.7_wp
        real(wp) :: weight(LEVELS), a, b, c, total, x(MOST), y(MOST), misfit, best, passed
        real(wp) :: quantile(3)
        real(wp), parameter :: WANTED(3) = [0.05_wp, 0.5_wp, 0.95_wp]
        integer :: i, j, k, m, q, round
        logical :: chosen(MOST)
        chosen(:n) = compiler(:n) == 'new' .and. suite(:n) == of
        m = count(chosen(:n))
        x(:m) = pack(day(:n), chosen(:n))
        x(:m) = x(:m) - x(1)
        y(:m) = 100 - pack(share(:n), chosen(:n))
        weight = 0
        best = huge(best)
        do round = 1, 2                              ! the best fit first, so that no weight is too small
            do k = 1, TIMES
                c = 0.05_wp*exp((k - 1)*log(100.0_wp)/(TIMES - 1))
                do j = 1, HEIGHTS
                    b = 60.0_wp*j/HEIGHTS
                    do i = 1, LEVELS
                        a = 40.0_wp*(i - 0.5_wp)/LEVELS
                        misfit = sum((y(:m) - a - b*exp(-x(:m)/c))**2)/(2*ERROR**2)
                        if (round == 1) best = min(best, misfit)
                        if (round == 2) weight(i) = weight(i) + exp(best - misfit)
                    end do
                end do
            end do
        end do
        total = sum(weight)
        do q = 1, 3
            passed = 0
            do i = 1, LEVELS
                passed = passed + weight(i)/total
                if (passed >= WANTED(q)) exit
            end do
            quantile(q) = 100 - 40.0_wp*(i - 0.5_wp)/LEVELS
        end do
        write (unit, '(3a, 3(f0.1, a))') '#let level_', trim(of), ' = (low: ', quantile(3), ', middle: ', quantile(2), &
            ', high: ', quantile(1), ')'
    end subroutine write_level

end program history
