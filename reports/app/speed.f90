program speed
    !! speed RESULTS SERIES FOLDER: figures and numbers on the time of programs. RESULTS and SERIES are outputs of the benchmark
    !! program, SERIES with older versions of ffc in place of other compilers.
    use fortplot, only: wp, figure, plot, xlabel, ylabel, legend, savefig, xlim, ylim, set_yscale
    implicit none
    integer, parameter :: MOST = 1000
    real(wp), parameter :: BLUE(3) = [0.0_wp, 0.447_wp, 0.698_wp], ORANGE(3) = [0.835_wp, 0.369_wp, 0.0_wp], &
        GREEN(3) = [0.0_wp, 0.620_wp, 0.451_wp], PINK(3) = [0.8_wp, 0.475_wp, 0.655_wp], BLACK(3) = 0.0_wp, GREY(3) = 0.65_wp
    character(12), parameter :: OTHERS(4) = [character(12) :: 'gfortran', 'flang', 'ifx', 'nvfortran']
    character(8), parameter :: VERSIONS(4) = [character(8) :: 'before', 'first', 'vectors', 'now']
    real(wp), parameter :: HOURS(4) = [0.0_wp, 1.16_wp, 2.80_wp, 7.6_wp]     ! after 29 December, 16:25 UTC
    real(wp), parameter :: T95(2:30) = [12.706_wp, 4.303_wp, 3.182_wp, 2.776_wp, 2.571_wp, 2.447_wp, 2.365_wp, 2.306_wp, &
        2.262_wp, 2.228_wp, 2.201_wp, 2.179_wp, 2.160_wp, 2.145_wp, 2.131_wp, 2.120_wp, 2.110_wp, 2.101_wp, 2.093_wp, &
        2.086_wp, 2.080_wp, 2.074_wp, 2.069_wp, 2.064_wp, 2.060_wp, 2.056_wp, 2.052_wp, 2.048_wp, 2.045_wp]
    character(16) :: compiler(MOST)
    character(32) :: program_name(MOST), names(MOST)
    real(wp) :: cycles(MOST), build(MOST), ratio(MOST), middle(4), x(MOST), best(MOST)
    character(256) :: argument, folder
    integer :: n, count, unit, k, i, facts

    call get_command_argument(3, folder)
    open (newunit=facts, file=trim(folder)//'/speed.typ', status='replace', action='write')
    call get_command_argument(2, argument)
    call read_results(trim(argument))
    call figure(figsize=[8.0_wp, 4.2_wp])
    do i = 1, count
        do k = 1, 4
            x(k) = of(VERSIONS(k), names(i))/of('gfortran', names(i))
        end do
        call plot(HOURS, x(:4), color=GREY, linewidth=1.0_wp)
    end do
    do k = 1, 4
        call ratios(trim(VERSIONS(k)), 'gfortran')
        middle(k) = exp(sum(log(ratio(:count)))/count)
        write (facts, '(3a, f0.1)') '#let version_', trim(VERSIONS(k)), ' = ', middle(k)
    end do
    call plot(HOURS, middle, label='mean of 8 programs', color=BLUE, linewidth=2.5_wp, marker='o', markersize=7.0_wp)
    call plot([0.0_wp, 8.0_wp], [1.0_wp, 1.0_wp], label='gfortran', color=ORANGE, linestyle='--', linewidth=1.8_wp)
    call set_yscale('log')
    call xlim(0.0_wp, 8.0_wp)
    call ylim(0.5_wp, 100.0_wp)
    call xlabel('hours since the last version without optimiser')
    call ylabel('time of ffc / time of gfortran')
    call legend('upper right')
    call savefig(trim(folder)//'/versions.png')

    call get_command_argument(1, argument)
    call read_results(trim(argument))
    call figure(figsize=[8.0_wp, 4.2_wp])
    do i = 1, count
        x(i) = i
        best(i) = huge(1.0_wp)
        do k = 1, 4
            best(i) = min(best(i), of(OTHERS(k), names(i)))
        end do
    end do
    call points('ffc', BLUE, 'o')
    call points('gfortran', ORANGE, 's')
    call points('flang', GREEN, '^')
    call points('ifx', PINK, 'D')
    call points('nvfortran', BLACK, 'x')
    call set_yscale('log')
    call xlim(0.5_wp, count + 3.0_wp)
    call ylim(0.8_wp, 10.0_wp)
    call xlabel('program')
    call ylabel('time / time of the fastest other compiler')
    call legend('upper right')
    call savefig(trim(folder)//'/compilers.png')
    write (facts, '(a)') '#let compared = ('
    do k = 1, 4
        call ratios('ffc', trim(OTHERS(k)))
        call write_estimate(trim(OTHERS(k)))
    end do
    ratio(:count) = [(of('ffc', names(i))/best(i), i=1, count)]
    call write_estimate('fastest')
    write (facts, '(a)') ')'
    write (facts, '(a)') '#let programs = ('
    do i = 1, count
        write (facts, '(3a, 5(f0.0, a), f0.1, a)') '("', trim(names(i)), '", ', of('ffc', names(i)), ', ', &
            of('gfortran', names(i)), ', ', of('flang', names(i)), ', ', of('ifx', names(i)), ', ', of('nvfortran', names(i)), &
            ', ', of('ffc', names(i))/best(i), '),'
    end do
    write (facts, '(a)') ')'
    write (facts, '(a, 5(a, f0.0), a)') '#let build = ', '(ffc: ', mean_build('ffc'), ', gfortran: ', mean_build('gfortran'), &
        ', flang: ', mean_build('flang'), ', ifx: ', mean_build('ifx'), ', nvfortran: ', mean_build('nvfortran'), ')'
    close (facts)

contains

    subroutine read_results(file)                    ! ROUND COMPILER PROGRAM AREA MCYCLES BUILD_MS VERDICT
        character(*), intent(in) :: file
        character(200) :: line
        character(16) :: area, verdict
        integer :: round, status
        open (newunit=unit, file=file, status='old', action='read')
        n = 0
        count = 0
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (line == '' .or. line(1:1) == '#') cycle
            n = n + 1
            read (line, *) round, compiler(n), program_name(n), area, cycles(n), build(n), verdict
            if (verdict /= 'right') error stop 'a program without a right result has no time'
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

    subroutine ratios(one, other)
        character(*), intent(in) :: one, other
        integer :: j
        ratio(:count) = [(of(one, names(j))/of(other, names(j)), j=1, count)]
    end subroutine ratios

    subroutine points(which, colour, sign)
        character(*), intent(in) :: which, sign
        real(wp), intent(in) :: colour(3)
        integer :: j
        call plot(x(:count), [(of(which, names(j))/best(j), j=1, count)], label=which, color=colour, linestyle='', &
            linewidth=0.0_wp, marker=sign, markersize=8.0_wp)
    end subroutine points

    subroutine write_estimate(name)
        !! The logarithms of the ratios are normal with unknown mean and spread. Flat priors for the mean and the logarithm of the
        !! spread give Student's distribution for the mean, and a wider one for a further program.
        character(*), intent(in) :: name
        real(wp) :: mean, spread, half, wide
        mean = sum(log(ratio(:count)))/count
        spread = sqrt(sum((log(ratio(:count)) - mean)**2)/(count - 1))
        half = T95(count)*spread/sqrt(real(count, wp))
        wide = T95(count)*spread*sqrt(1 + 1.0_wp/count)
        write (facts, '(3a, 5(f0.2, a))') '("', name, '", ', exp(mean), ', ', exp(mean - half), ', ', exp(mean + half), ', ', &
            exp(mean - wide), ', ', exp(mean + wide), '),'
    end subroutine write_estimate

    real(wp) function mean_build(which)
        character(*), intent(in) :: which
        integer :: j
        mean_build = 0
        do j = 1, n
            if (compiler(j) == which) mean_build = mean_build + build(j)/count
        end do
    end function mean_build

end program speed
