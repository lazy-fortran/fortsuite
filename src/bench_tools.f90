module bench_tools
    !! What the benchmark programs share: lists in files, and outputs that agree with those of another compiler
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private
    public :: TEXT, read_lines, agree

    integer, parameter :: TEXT = 400

contains

    subroutine read_lines(file, lines)               ! without empty ones and comments
        character(*), intent(in) :: file
        character(TEXT), allocatable, intent(out) :: lines(:)
        character(TEXT) :: line
        integer :: unit, status
        allocate (lines(0))
        open (newunit=unit, file=file, status='old', action='read')
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (line /= '' .and. line(1:1) /= '#') lines = [lines, line]
        end do
        close (unit)
    end subroutine read_lines

    logical function agree(file, other, tolerance)   ! tolerance: relative, of each number
        character(*), intent(in) :: file, other
        real(real64), intent(in) :: tolerance
        character(TEXT) :: one, two
        integer :: first, second, status, end_of_two
        open (newunit=first, file=file, status='old', action='read')
        open (newunit=second, file=other, status='old', action='read')
        do
            read (first, '(a)', iostat=status) one
            read (second, '(a)', iostat=end_of_two) two
            agree = (status /= 0) .eqv. (end_of_two /= 0)
            if (status /= 0 .or. end_of_two /= 0) exit
            agree = are_same(one, two, tolerance)
            if (.not. agree) exit
        end do
        close (first)
        close (second)
    end function agree

    logical function are_same(one, two, most)
        character(*), intent(in) :: one, two
        real(real64), intent(in) :: most
        real(real64) :: a(20), b(20)
        integer :: n, status
        are_same = one == two
        if (are_same .or. most <= 0) return
        do n = 1, 20
            read (one, *, iostat=status) a(:n)
            if (status /= 0) exit
            read (two, *, iostat=status) b(:n)
            if (status /= 0) return
        end do
        n = n - 1
        if (n == 0) return
        are_same = all(abs(a(:n) - b(:n)) <= most*max(abs(a(:n)), abs(b(:n))))
    end function are_same

end module bench_tools
