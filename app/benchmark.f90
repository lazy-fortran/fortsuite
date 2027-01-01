program benchmark
    !! benchmark ROUND RUNS [CPU]: builds the programs of a round with all compilers of bench/compilers.txt, runs them by turns and
    !! prints a line for each: ROUND COMPILER PROGRAM AREA MCYCLES BUILD_MS VERDICT. The least of RUNS runs counts.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use bench_tools, only: TEXT, read_lines, agree
    implicit none
    integer, parameter :: MOST = 200
    character(*), parameter :: WORK = 'build/benchmark/'
    character(16) :: compiler(MOST)
    character(TEXT) :: command(MOST)
    character(32) :: name(MOST), area(MOST)
    integer :: round(MOST)
    real(real64) :: tolerance(MOST), cycles(MOST, 20), build_time(MOST, 20)
    character(12) :: verdict(MOST, 20)
    character(16) :: argument
    integer :: compilers, programs, wanted, runs, cpu, i, c, r

    call get_command_argument(1, argument)
    read (argument, *) wanted
    call get_command_argument(2, argument)
    read (argument, *) runs
    cpu = 10
    call get_command_argument(3, argument)
    if (argument /= '') read (argument, *) cpu
    call read_lists()
    cycles = huge(1.0_real64)
    build_time = huge(1.0_real64)
    verdict = 'right'
    do i = 1, programs
        do c = 1, compilers
            call build(i, c)
        end do
    end do
    do r = 1, runs
        do i = 1, programs
            do c = 1, compilers
                if (verdict(i, c) == 'right') call run(i, c)
            end do
        end do
    end do
    do i = 1, programs
        do c = 1, compilers
            if (verdict(i, c) == 'right') then
                if (.not. agree(folder(i, 2)//'output', folder(i, c)//'output', tolerance(i))) verdict(i, c) = 'wrong'
            end if
            if (verdict(i, c) /= 'right') cycles(i, c) = 0
            print '(i0, 1x, a, 1x, a, 1x, a, 1x, f0.1, 1x, f0.0, 1x, a)', wanted, trim(compiler(c)), trim(name(i)), trim(area(i)), &
                cycles(i, c), build_time(i, c), trim(verdict(i, c))
        end do
    end do

contains

    subroutine read_lists()
        character(TEXT), allocatable :: lines(:)
        integer :: k
        call read_lines('bench/compilers.txt', lines)
        compilers = size(lines)
        do k = 1, compilers
            compiler(k) = lines(k)(:index(lines(k), ' '))
            command(k) = lines(k)(index(lines(k), ' ') + 1:)
        end do
        if (compiler(2) /= 'gfortran') error stop 'gfortran has to be the second compiler'
        call read_lines('bench/programs.txt', lines)
        programs = 0
        do k = 1, size(lines)
            programs = programs + 1
            read (lines(k), *) name(programs), area(programs), round(programs), tolerance(programs)
            if (round(programs) /= wanted) programs = programs - 1
        end do
        if (programs == 0) error stop 'no program in this round'
    end subroutine read_lists

    function folder(i, c)
        integer, intent(in) :: i, c
        character(:), allocatable :: folder
        folder = WORK//trim(compiler(c))//'/'//trim(name(i))//'/'
    end function folder

    subroutine build(i, c)                           ! three times, because the first one reads the compiler from the disk
        integer, intent(in) :: i, c
        integer :: k, status
        integer(int64) :: from, to, rate
        do k = 1, 3
            call execute_command_line('rm -rf '//folder(i, c)//' && mkdir -p '//folder(i, c))
            call system_clock(from, rate)
            call execute_command_line('cd '//folder(i, c)//' && timeout 60 '//trim(command(c))// &
                ' "$OLDPWD"/bench/programs/'//trim(name(i))//'.f90 -o program > messages 2>&1', exitstat=status)
            call system_clock(to)
            if (status /= 0) then
                verdict(i, c) = 'rejected'
                build_time(i, c) = 0
                return
            end if
            build_time(i, c) = min(build_time(i, c), 1000.0_real64*(to - from)/rate)
        end do
    end subroutine build

    subroutine run(i, c)
        integer, intent(in) :: i, c
        character(8) :: number
        integer :: status
        real(real64) :: count
        write (number, '(i0)') cpu
        call execute_command_line('cd '//folder(i, c)//' && taskset -c '//trim(number)// &
            ' perf stat -x, -o counts -e cycles:u timeout 20 ./program > output 2> errors', exitstat=status)
        if (status /= 0) then
            verdict(i, c) = 'broken'
            return
        end if
        call read_count(folder(i, c)//'counts', count)
        cycles(i, c) = min(cycles(i, c), count/1.0e6_real64)
    end subroutine run

    subroutine read_count(file, count)               ! lines with the number, the unit and the name of the event
        character(*), intent(in) :: file
        real(real64), intent(out) :: count
        character(TEXT) :: line
        integer :: unit, status
        count = 0
        open (newunit=unit, file=file, status='old', action='read')
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (index(line, 'cycles') > 0) read (line(:index(line, ',') - 1), *) count
        end do
        close (unit)
        if (count <= 0) error stop 'perf counts no cycles here'
    end subroutine read_count

end program benchmark
