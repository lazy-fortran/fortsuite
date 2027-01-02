program pareto
    !! pareto RESULTS FIGURE [NAME]: time to compile against speed of the programs, from the lines of the program levels. Prints both for each
    !! compiler and level, as geometric means over the programs that all of them translate correctly. FRONT marks those that no other
    !! one beats in both. lfortran has the programs that it can translate, each compared with gfortran -O2 for the same ones.
    use fortplot, only: wp, figure, plot, text, xlabel, ylabel, legend, savefig, xlim, ylim, set_xticks, title, COORD_DATA
    implicit none
    integer, parameter :: MOST = 64
    character(16) :: compiler(MOST), level(MOST), now(2), verdict
    character(32) :: programs(200), name
    character(200) :: line, file
    real(wp) :: build(200, MOST), run(200, MOST), compile(MOST), speed(MOST), a, b
    logical :: is_right(200, MOST), counts(200), is_front(MOST)
    integer :: n, m, c, p, reference, unit, status

    call get_command_argument(1, file)
    open (newunit=unit, file=trim(file), status='old', action='read')
    n = 0
    m = 0
    is_right = .false.
    do
        read (unit, '(a)', iostat=status) line
        if (status /= 0) exit
        if (line(1:1) == '#' .or. line == '') cycle
        read (line, *) name, now, a, b, verdict
        p = findloc(programs(:m), name, 1)
        if (p == 0) m = m + 1
        if (p == 0) p = m
        programs(p) = name
        c = findloc(compiler(:n) == now(1) .and. level(:n) == now(2), .true., 1)
        if (c == 0) n = n + 1
        if (c == 0) c = n
        compiler(c) = now(1)
        level(c) = now(2)
        build(p, c) = a
        run(p, c) = b
        is_right(p, c) = verdict == 'right'
    end do
    close (unit)

    reference = findloc(compiler(:n) == 'gfortran' .and. level(:n) == 'O2', .true., 1)
    counts = .false.
    do p = 1, m
        counts(p) = all(is_right(p, :n) .or. compiler(:n) == 'lfortran')
    end do
    a = mean(build(:, reference), counts)
    do c = 1, n
        if (compiler(c) == 'lfortran') then
            compile(c) = a*mean(build(:, c)/max(build(:, reference), tiny(a)), is_right(:, c) .and. is_right(:, reference))
            speed(c) = mean(run(:, reference)/max(run(:, c), tiny(a)), is_right(:, c) .and. is_right(:, reference))
        else
            compile(c) = mean(build(:, c), counts)
            speed(c) = mean(run(:, reference)/max(run(:, c), tiny(a)), counts)
        end if
    end do
    do c = 1, n
        is_front(c) = .not. any(compile(:n) <= compile(c) .and. speed(:n) >= speed(c) .and. &
                                (compile(:n) < compile(c) .or. speed(:n) > speed(c)))
    end do
    print '(a, i0, a, i0, a)', '# ', count(counts), ' of ', m, ' programs. COMPILER LEVEL COMPILE_MS SPEED (gfortran -O2 = 1) PROGRAMS'
    do c = 1, n
        print '(a10, 1x, a15, f8.1, f7.3, i4, a)', compiler(c), level(c), compile(c), speed(c), &
            merge(count(is_right(:m, c)), count(counts), compiler(c) == 'lfortran'), merge('  FRONT', '       ', is_front(c))
    end do
    call get_command_argument(2, file)
    call draw(trim(file))

contains

    real(wp) function mean(values, chosen)           ! geometric
        real(wp), intent(in) :: values(:)
        logical, intent(in) :: chosen(:)
        mean = exp(sum(log(max(pack(values, chosen), 1.0e-3_wp)))/max(count(chosen), 1))
    end function mean

    subroutine draw(file)
        character(*), intent(in) :: file
        real(wp), parameter :: GREY(3) = [0.55_wp, 0.55_wp, 0.55_wp], INK(3) = [0.1_wp, 0.1_wp, 0.1_wp]
        real(wp), parameter :: STEPS(5) = [1.0_wp, 1.5_wp, 2.0_wp, 4.0_wp, 6.0_wp]
        real(wp) :: times(50), first, last, unit
        character(8) :: marks(50)
        character(80) :: heading, what
        integer :: k, used
        call figure(figsize=[10.0_wp, 6.5_wp])
        call get_command_argument(3, what)        ! of the programs
        if (what == '') what = 'programs'
        write (heading, '(a, i0, 3a)') 'Compile time and speed of ', count(counts), ' ', trim(what), ', geometric means'
        call title(trim(heading))
        unit = merge(1000.0_wp, 1.0_wp, minval(compile(:n)) > 2000)
        used = 0
        do k = 0, 49                                 ! the marks around all times
            times(used + 1) = STEPS(mod(k, 5) + 1)*10.0_wp**(k/5)
            if (STEPS(mod(k + 1, 5) + 1)*10.0_wp**((k + 1)/5) <= minval(compile(:n))) cycle
            used = used + 1
            write (marks(used), '(i0)') nint(times(used)/unit)
            if (abs(times(used)/unit - nint(times(used)/unit)) > 0.01_wp) write (marks(used), '(f3.1)') times(used)/unit
            if (times(used) > 1.2_wp*maxval(compile(:n))) exit
        end do
        last = times(used)
        first = times(1)
        call draw_front(last)
        call series('ffc', [0.145_wp, 0.490_wp, 0.878_wp], 'o')
        call series('gfortran', [0.957_wp, 0.447_wp, 0.188_wp], 's')
        call series('flang', [0.0_wp, 0.722_wp, 0.580_wp], '^')
        call series('ifx', INK, 'D')
        call series('nvfortran', GREY, 'v')
        call series('lfortran', GREY, 'x')
        call xlim(log10(first), log10(last))         ! text on a logarithmic axis of fortplot is in the wrong place
        call set_xticks(log10(times(:used)), marks(:used))
        call ylim(0.0_wp, 1.1_wp*maxval(speed(:n)))
        call xlabel('Time to build, '//merge('s ', 'ms', unit > 1))
        call ylabel('Speed of the programs, gfortran -O2 = 1')
        call legend('lower right')
        call savefig(file)
    end subroutine draw

    subroutine draw_front(end_of_axis)               ! what the best ones so far reach within each time
        real(wp), intent(in) :: end_of_axis
        real(wp) :: x(2*MOST + 2), y(2*MOST + 2), best, last
        integer :: k, count_of, next
        last = 0
        best = 0
        count_of = 0
        do
            next = 0
            do k = 1, n
                if (.not. is_front(k) .or. compile(k) <= last) cycle
                if (next > 0) then
                    if (compile(k) > compile(next)) cycle
                end if
                next = k
            end do
            if (next == 0) exit
            x(count_of + 1:count_of + 2) = compile(next)
            y(count_of + 1:count_of + 2) = [best, speed(next)]
            count_of = count_of + 2
            best = speed(next)
            last = compile(next)
        end do
        x(count_of + 1) = end_of_axis
        y(count_of + 1) = best
        call plot(log10(x(:count_of + 1)), y(:count_of + 1), label='Pareto front', color=[0.8_wp, 0.8_wp, 0.8_wp], linewidth=5.0_wp)
    end subroutine draw_front

    subroutine series(name, colour, marker)
        character(*), intent(in) :: name, marker
        real(wp), intent(in) :: colour(3)
        character(40) :: label
        integer :: k, first
        if (.not. any(compiler(:n) == name)) return
        call plot(pack(log10(compile(:n)), compiler(:n) == name), pack(speed(:n), compiler(:n) == name), label=name, color=colour, &
            linestyle='-', linewidth=1.5_wp, marker=marker, markersize=8.0_wp)
        first = 0
        do k = 1, n                                  ! one label for neighbours that would cover each other
            if (compiler(k) /= name) cycle
            if (first == 0) first = k
            if (k < n) then
                if (compiler(k + 1) == name .and. abs(log10(compile(k + 1)/compile(first))) < 0.06_wp .and. &
                    abs(speed(k + 1) - speed(first)) < 0.035_wp) cycle
            end if
            label = level(k)
            if (first < k) label = trim(level(first))//' to '//level(k)
            call text(log10(compile(k)) + 0.01_wp, speed(k) - 0.01_wp, trim(label), coord_type=COORD_DATA, font_size=8.0_wp)
            first = 0
        end do
    end subroutine series

end program pareto
