program bayes
    !! bayes SEEN UNSEEN FIRST FOLDER: how much of the tuning carries over to unseen programs, and when ffc passes the others.
    !! SEEN and UNSEEN hold the times of all versions of ffc and of gfortran on the opened rounds and on the newest one, FIRST the
    !! first look of all compilers at the newest one. The work of the last interval was tuned on the opened rounds alone.
    use fortplot, only: wp, figure, plot, xlabel, ylabel, legend, savefig, xlim, ylim, set_yscale
    implicit none
    integer, parameter :: MOST = 400, DRAWS = 200000, STAGES = 7
    character(12), parameter :: VERSIONS(STAGES) = [character(12) :: 'before', 'first', 'vectors', 'start', 'tuned', 'loops', &
        'functions']
    character(12), parameter :: OTHERS(4) = [character(12) :: 'gfortran', 'flang', 'ifx', 'nvfortran']
    real(wp), parameter :: HOURS(STAGES) = [0.0_wp, 1.16_wp, 2.80_wp, 7.43_wp, 8.6_wp, 9.13_wp, 11.35_wp]    ! after 29 December, 16:25 UTC
    real(wp), parameter :: BLUE(3) = [0.0_wp, 0.447_wp, 0.698_wp], ORANGE(3) = [0.835_wp, 0.369_wp, 0.0_wp], &
        GREEN(3) = [0.0_wp, 0.620_wp, 0.451_wp], GREY(3) = 0.65_wp
    character(12) :: compiler(MOST)
    character(32) :: program_name(MOST), names(MOST)
    real(wp) :: cycles(MOST), y(40, STAGES), seen(STAGES), unseen(STAGES), low(STAGES), high(STAGES)
    real(wp) :: gain_seen(DRAWS), gain_unseen(DRAWS), share(DRAWS), level(DRAWS), drift(DRAWS), spread(DRAWS), x(40), length(STAGES - 2)
    real(wp) :: ahead(0:24), middle(0:24), bottom(0:24), top(0:24)
    character(256) :: argument, folder
    integer :: n, count, valid, facts, k, i, t

    call random_seed(put=[(4711 + i, i=1, 64)])
    call get_command_argument(4, folder)
    open (newunit=facts, file=trim(folder)//'/bayes.typ', status='replace', action='write')
    call figure(figsize=[8.0_wp, 4.4_wp])
    call get_command_argument(1, argument)
    call read_results(trim(argument))
    call logarithms()
    do k = 1, STAGES
        seen(k) = sum(y(:count, k))/count
    end do
    x(:count) = y(:count, STAGES - 1) - y(:count, STAGES)
    call draw_means(x(:count), gain_seen)
    call get_command_argument(2, argument)
    call read_results(trim(argument))
    call logarithms()
    do i = 1, count
        call plot(HOURS, exp(y(i, :)), color=GREY, linewidth=0.8_wp)
    end do
    do k = 1, STAGES
        unseen(k) = sum(y(:count, k))/count
        call draw_means(y(:count, k), level)
        call sort(level)
        low(k) = quantile(level, 0.025_wp)
        high(k) = quantile(level, 0.975_wp)
        write (facts, '(3a, 4(f0.2, a))') '#let unseen_', trim(VERSIONS(k)), ' = (mean: ', exp(unseen(k)), ', low: ', exp(low(k)), &
            ', high: ', exp(high(k)), ', seen: ', exp(seen(k)), ')'
    end do
    call plot(HOURS, exp(seen), label='rounds 1 to 3, used for tuning', color=GREEN, linestyle='--', linewidth=2.0_wp, marker='s', &
        markersize=6.0_wp)
    call plot(HOURS, exp(unseen), label='round 4, never used', color=BLUE, linewidth=2.5_wp, marker='o', markersize=7.0_wp)
    call plot([0.0_wp, 12.0_wp], [1.0_wp, 1.0_wp], label='gfortran', color=ORANGE, linewidth=1.8_wp)
    call set_yscale('log')
    call xlim(0.0_wp, 12.0_wp)
    call ylim(0.5_wp, 100.0_wp)
    call xlabel('hours since the last version without optimiser')
    call ylabel('time of ffc / time of gfortran')
    call legend('upper right')
    call savefig(trim(folder)//'/generalisation.png')

    ! The gain of the last interval, on the programs it was tuned on and on the others
    x(:count) = y(:count, STAGES - 1) - y(:count, STAGES)
    call draw_means(x(:count), gain_unseen)
    share = gain_unseen/gain_seen
    write (facts, '(a, f0.2, a)') '#let more_than_nothing = ', real(sum(merge(1, 0, gain_unseen > 0)), wp)/DRAWS, ''
    call write_range('gain_seen', exp(gain_seen))
    call write_range('gain_unseen', exp(gain_unseen))
    call write_range('share', share)

    ! The forecast: a random walk with a drift, so a long interval of work counts more than a short one. The first interval, which
    ! brought registers at all, does not count. The present level comes from the newest round
    do k = 2, STAGES - 1
        x(k - 1) = unseen(k) - unseen(k + 1)
        length(k - 1) = HOURS(k + 1) - HOURS(k)
        write (facts, '(a, i0, a, f0.3)') '#let rate_', k, ' = ', x(k - 1)/length(k - 1)
    end do
    call draw_drifts(x(:STAGES - 2), length, drift, spread)
    write (facts, '(a, f0.3)') '#let drift = ', sum(x(:STAGES - 2))/sum(length)
    call draw_means(y(:count, STAGES), level)
    do t = 0, 24
        do i = 1, DRAWS
            gain_seen(i) = level(i) - drift(i)*t + spread(i)*sqrt(real(t, wp))*normal()
        end do
        ahead(t) = real(sum(merge(1, 0, gain_seen <= 0)), wp)/DRAWS
        call sort(gain_seen)
        middle(t) = exp(quantile(gain_seen, 0.5_wp))
        bottom(t) = exp(quantile(gain_seen, 0.1_wp))
        top(t) = exp(quantile(gain_seen, 0.9_wp))
    end do
    do t = 6, 24, 6
        write (facts, '(a, i0, 4(a, f0.2), a)') '#let after_', t, ' = (passed: ', ahead(t), ', mean: ', middle(t), ', low: ', &
            bottom(t), ', high: ', top(t), ')'
    end do
    call figure(figsize=[8.0_wp, 3.8_wp])
    call plot([(real(t, wp), t=0, 12)], middle(:12), label='median', color=BLUE, linewidth=2.5_wp)
    call plot([(real(t, wp), t=0, 12)], bottom(:12), label='80 % range', color=BLUE, linestyle='--', linewidth=1.5_wp)
    call plot([(real(t, wp), t=0, 12)], top(:12), color=BLUE, linestyle='--', linewidth=1.5_wp)
    call plot([0.0_wp, 12.0_wp], [1.0_wp, 1.0_wp], label='gfortran', color=ORANGE, linewidth=1.8_wp)
    call xlim(0.0_wp, 12.0_wp)
    call ylim(0.0_wp, 4.0_wp)
    call xlabel('further hours of work on speed')
    call ylabel('time of ffc / time of gfortran')
    call legend('upper right')
    call savefig(trim(folder)//'/forecast.png')

    ! All compilers at their first look at the newest round
    call get_command_argument(3, argument)
    call read_results(trim(argument))
    write (facts, '(a)') '#let newest = ('
    do i = 1, count
        write (facts, '(3a, 5(f0.0, a))') '("', trim(names(i)), '", ', of('ffc', names(i)), ', ', of('gfortran', names(i)), ', ', &
            of('flang', names(i)), ', ', of('ifx', names(i)), ', ', of('nvfortran', names(i)), '),'
    end do
    write (facts, '(a)') ')'
    write (facts, '(a)') '#let compared = ('
    do k = 1, 4
        valid = 0
        do i = 1, count
            if (of(OTHERS(k), names(i)) <= 0) cycle
            valid = valid + 1
            x(valid) = log(of('ffc', names(i))/of(OTHERS(k), names(i)))
        end do
        call draw_means(x(:valid), level)
        call sort(level)
        write (facts, '(3a, 3(f0.2, a))') '("', trim(OTHERS(k)), '", ', exp(sum(x(:valid))/valid), ', ', &
            exp(quantile(level, 0.025_wp)), ', ', exp(quantile(level, 0.975_wp)), '),'
    end do
    write (facts, '(a)') ')'
    close (facts)

contains

    subroutine read_results(file)                    ! ROUND COMPILER PROGRAM AREA MCYCLES BUILD_MS VERDICT
        character(*), intent(in) :: file
        character(200) :: line
        character(16) :: area, verdict
        real(wp) :: build
        integer :: round, status, unit
        open (newunit=unit, file=file, status='old', action='read')
        n = 0
        count = 0
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (line == '' .or. line(1:1) == '#') cycle
            n = n + 1
            read (line, *) round, compiler(n), program_name(n), area, cycles(n), build, verdict
            if (verdict /= 'right') cycles(n) = 0    ! a wrong result has no time
            if (any(names(:count) == program_name(n))) cycle
            count = count + 1
            names(count) = program_name(n)
        end do
        close (unit)
    end subroutine read_results

    real(wp) function of(which, name)
        character(*), intent(in) :: which, name
        integer :: j
        do j = 1, n
            if (compiler(j) == which .and. program_name(j) == name) exit
        end do
        if (j > n) error stop 'a time is missing'
        of = cycles(j)
    end function of

    subroutine logarithms()
        integer :: j, s
        do s = 1, STAGES
            y(:count, s) = [(log(of(VERSIONS(s), names(j))/of('gfortran', names(j))), j=1, count)]
        end do
    end subroutine logarithms

    subroutine draw_means(values, mean)
        !! From the posterior of the mean of a normal distribution with unknown spread, flat priors for the mean and log spread
        real(wp), intent(in) :: values(:)
        real(wp), intent(out) :: mean(:)
        real(wp) :: middle_value, squares, chi
        integer :: i, j, m
        m = size(values)
        middle_value = sum(values)/m
        squares = sum((values - middle_value)**2)
        do i = 1, size(mean)
            chi = 0
            do j = 1, m - 1
                chi = chi + normal()**2
            end do
            mean(i) = middle_value + sqrt(squares/chi/m)*normal()
        end do
    end subroutine draw_means

    subroutine draw_drifts(falls, lengths, drift, spread)
        !! A fall in an interval of h hours is normal with the mean drift*h and the variance spread**2*h, flat priors for drift and
        !! log spread
        real(wp), intent(in) :: falls(:), lengths(:)
        real(wp), intent(out) :: drift(:), spread(:)
        real(wp) :: middle_value, squares, chi
        integer :: i, j
        middle_value = sum(falls)/sum(lengths)
        squares = sum((falls - middle_value*lengths)**2/lengths)
        do i = 1, size(drift)
            chi = 0
            do j = 1, size(falls) - 1
                chi = chi + normal()**2
            end do
            spread(i) = sqrt(squares/chi)
            drift(i) = middle_value + spread(i)/sqrt(sum(lengths))*normal()
        end do
    end subroutine draw_drifts

    real(wp) function normal()
        real(wp) :: u(2)
        call random_number(u)
        normal = sqrt(-2*log(1 - u(1)))*cos(6.283185307179586_wp*u(2))
    end function normal

    subroutine write_range(name, values)
        character(*), intent(in) :: name
        real(wp), intent(in) :: values(:)
        real(wp) :: sorted(size(values))
        sorted = values
        call sort(sorted)
        write (facts, '(3a, 3(f0.2, a))') '#let ', name, ' = (median: ', quantile(sorted, 0.5_wp), ', low: ', &
            quantile(sorted, 0.025_wp), ', high: ', quantile(sorted, 0.975_wp), ')'
    end subroutine write_range

    real(wp) function quantile(sorted, p)
        real(wp), intent(in) :: sorted(:), p
        quantile = sorted(max(1, nint(p*size(sorted))))
    end function quantile

    recursive subroutine sort(a)
        real(wp), intent(inout) :: a(:)
        real(wp) :: pivot, keep
        integer :: i, j
        if (size(a) < 2) return
        pivot = a((size(a) + 1)/2)
        i = 1
        j = size(a)
        do
            do while (a(i) < pivot)
                i = i + 1
            end do
            do while (pivot < a(j))
                j = j - 1
            end do
            if (i <= j) then
                keep = a(i)
                a(i) = a(j)
                a(j) = keep
                i = i + 1
                j = j - 1
            end if
            if (i > j) exit
        end do
        call sort(a(:j))
        call sort(a(i:))
    end subroutine sort

end program bayes
