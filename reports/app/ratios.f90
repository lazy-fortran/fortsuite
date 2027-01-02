program ratios
    !! ratios RESULTS FIGURE: time of ffc divided by that of gfortran for each program, both with O3-v3, in the order of the ratio.
    !! One curve for the default of ffc and one for its conventional mode, from the lines of bench/milca.sh.
    use fortplot, only: wp, figure, plot, xlabel, ylabel, legend, savefig, xlim, ylim, grid
    implicit none
    character(16), parameter :: LEVELS(2) = ['O3-v3           ', 'conventional-v3 ']
    real(wp) :: times(500, 3), all_programs(2), one(2) = 1
    integer :: programs, k
    character(200) :: file

    call read_times()
    all_programs = [0.0_wp, real(programs + 1, wp)]
    call figure(figsize=[9.0_wp, 4.5_wp])
    call plot(all_programs, one, color=[0.55_wp, 0.55_wp, 0.55_wp], linewidth=1.0_wp)
    call draw(1, 'default', [0.0_wp, 0.447_wp, 0.698_wp])
    call draw(2, 'conventional', [0.902_wp, 0.624_wp, 0.0_wp])
    call xlim(0.0_wp, real(programs + 1, wp))
    call ylim(0.0_wp, 1.5_wp)
    call xlabel('Tests of MILCA, sorted')
    call ylabel('Time of ffc / time of gfortran')
    call legend('lower right')
    call get_command_argument(2, file)
    call savefig(trim(file))

contains

    subroutine read_times()                          ! 0: no right result
        character(64) :: names(500), name
        character(16) :: compiler, level, verdict
        character(200) :: line
        real(wp) :: build, run
        integer :: unit, status, p, c
        call get_command_argument(1, file)
        open (newunit=unit, file=trim(file), status='old', action='read')
        programs = 0
        times = 0
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (line(1:1) == '#' .or. line == '') cycle
            read (line, *) name, compiler, level, build, run, verdict
            p = findloc(names(:programs), name, 1)
            if (p == 0) then
                programs = programs + 1
                p = programs
                names(p) = name
            end if
            c = findloc(LEVELS, level, 1)
            if (compiler == 'gfortran') c = merge(3, 0, level == LEVELS(1))
            if (c > 0 .and. verdict == 'right') times(p, c) = run
        end do
        close (unit)
    end subroutine read_times

    subroutine draw(level, name, colour)
        integer, intent(in) :: level
        character(*), intent(in) :: name
        real(wp), intent(in) :: colour(3)
        real(wp), allocatable :: r(:)
        real(wp) :: least
        integer :: i, j
        r = pack(times(:programs, level)/max(times(:programs, 3), 1.0_wp), times(:programs, level) > 0 .and. times(:programs, 3) > 0)
        do i = 1, size(r) - 1
            j = i - 1 + minloc(r(i:), 1)
            least = r(j)
            r(j) = r(i)
            r(i) = least
        end do
        call plot([(real(k, wp), k=1, size(r))], r, label=name, color=colour, linewidth=2.0_wp)
    end subroutine draw

end program ratios
