program levels
    !! levels PROGRAM...: builds programs of the benchmark with all compilers and levels of bench/levels.txt, runs them by turns and
    !! prints a line for each: PROGRAM COMPILER LEVEL BUILD_MS RUN_MS VERDICT. The least of 3 builds and of 5 runs counts, without the
    !! time that an empty command takes. Several processes with different programs can share a machine with enough free cores.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use bench_tools, only: TEXT, read_lines, agree
    implicit none
    character(TEXT), allocatable :: programs(:)
    character(32) :: wanted, name, area
    real(real64) :: tolerance, empty
    integer :: i, k, round, status

    call read_lines('bench/programs.txt', programs)
    empty = huge(empty)
    do k = 1, 20
        empty = min(empty, time_of('timeout 60 true', status))
    end do
    do k = 1, command_argument_count()
        call get_command_argument(k, wanted)
        do i = 1, size(programs)
            read (programs(i), *) name, area, round, tolerance
            if (name == wanted) call measure(trim(name))
        end do
    end do

contains

    subroutine measure(name)
        character(*), intent(in) :: name
        character(TEXT), allocatable :: lines(:)
        character(12), allocatable :: compiler(:), level(:), verdict(:)
        real(real64), allocatable :: build(:), run(:)
        integer :: c, r, n, reference
        call read_lines('bench/levels.txt', lines)
        n = size(lines)
        allocate (compiler(n), level(n), verdict(n), build(n), run(n))
        verdict = 'right'
        build = huge(1.0_real64)
        run = huge(1.0_real64)
        reference = 0
        do c = 1, n
            read (lines(c), *) compiler(c), level(c)
            lines(c) = after_words(lines(c), 2)
            if (compiler(c) == 'gfortran' .and. level(c) == 'O2') reference = c
            call execute_command_line('rm -rf '//folder(name, c)//' && mkdir -p '//folder(name, c))
        end do
        do r = 1, 8                                  ! by turns, so that a slow moment of the machine meets all
            do c = 1, n
                if (verdict(c) /= 'right') cycle
                if (r <= 3) then
                    build(c) = min(build(c), time_of('cd '//folder(name, c)//' && timeout 300 '//trim(lines(c))// &
                        ' "$OLDPWD"/bench/programs/'//name//'.f90 -o program > messages 2>&1', status))
                    if (status /= 0) verdict(c) = 'rejected'
                else
                    run(c) = min(run(c), time_of('cd '//folder(name, c)//' && timeout 100 ./program > output 2> errors', status))
                    if (status /= 0) verdict(c) = 'broken'
                end if
            end do
        end do
        do c = 1, n
            if (verdict(c) == 'right') then
                if (.not. agree(folder(name, reference)//'output', folder(name, c)//'output', tolerance)) verdict(c) = 'wrong'
            end if
            if (verdict(c) == 'rejected') build(c) = 0
            if (verdict(c) == 'rejected' .or. verdict(c) == 'broken') run(c) = 0
            print '(a, 2(1x, a), 2(1x, f0.2), 1x, a)', name, trim(compiler(c)), trim(level(c)), max(build(c) - empty, 0.0_real64), &
                max(run(c) - empty, 0.0_real64), trim(verdict(c))
        end do
    end subroutine measure

    function folder(name, c)
        character(*), intent(in) :: name
        integer, intent(in) :: c
        character(:), allocatable :: folder
        character(8) :: number
        write (number, '(i0)') c
        folder = 'build/levels/'//name//'/'//trim(number)//'/'
    end function folder

    function after_words(line, count) result(rest)
        character(*), intent(in) :: line
        integer, intent(in) :: count
        character(len(line)) :: rest
        integer :: k
        rest = adjustl(line)
        do k = 1, count
            rest = adjustl(rest(index(rest, ' '):))
        end do
    end function after_words

    real(real64) function time_of(command, status)   ! in milliseconds
        character(*), intent(in) :: command
        integer, intent(out) :: status
        integer(int64) :: from, to, rate
        call system_clock(from, rate)
        call execute_command_line(command, exitstat=status)
        call system_clock(to)
        time_of = 1000.0_real64*real(to - from, real64)/real(rate, real64)
    end function time_of

end program levels
