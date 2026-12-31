program compare
    !! What every compiler makes of every program of the suites, and where they disagree.
    !!   compare list SUITE...              the cases, `SUITE NAME` in each line
    !!   compare ask FOLDER SUITE NAME      the answers of all compilers in COMPILERS to one case, into FOLDER/SUITE/NAME
    !!   compare table FOLDER...            a line for each case on the standard input: what each compiler does
    use, intrinsic :: iso_fortran_env, only: input_unit
    use fortstd_string, only: string_list_t, split, contains_str
    use fortstd_system, only: file_exists
    use suite_cases, only: case_t, list_cases, read_case, absolute, variable
    use suite_judge, only: answer_t, ask, has_same_words, shall_be_valid
    use test_tools, only: begin, finish, fail, read_file, write_file, make_folder, number
    implicit none
    character(*), parameter :: LINE_END = new_line('a'), TAB = achar(9), MARK = '=== '
    character(*), parameter :: ALL = 'gfortran13 gfortran14 gfortran15 gfortran16 flang22 flang23 ifx nvfortran lfortran ffc'
    integer, parameter :: MOST = 20000               ! characters of an output that are kept

    select case (argument(1))
    case ('list')
        call list()
    case ('ask')
        call begin()
        call ask_all(argument(2), argument(3), argument(4))
        call finish('')
    case ('table')
        call show_table()
    case default
        call fail('compare list, ask or table')
    end select

contains

    subroutine list()
        type(string_list_t) :: names
        integer :: i, k
        do k = 2, command_argument_count()
            call list_cases(argument(k), names)
            do i = 1, names%n
                print '(3a)', argument(k), ' ', names%items(i)%s
            end do
        end do
    end subroutine list

    subroutine ask_all(folder, suite, name)
        character(*), intent(in) :: folder, suite, name
        type(case_t) :: this
        type(string_list_t) :: compilers
        type(answer_t) :: answer
        character(len=:), allocatable :: text, path
        integer :: i
        call read_case(suite, name, this)
        text = MARK // 'suite ' // stated(suite, this)
        do i = 1, this%options%n
            text = text // ' ' // this%options%items(i)%s
        end do
        text = text // LINE_END
        if (allocated(this%output)) text = text // start_of(this%output) // LINE_END
        compilers = split(variable('COMPILERS', ALL), ' ')
        do i = 1, compilers%n
            call ask(this, 'sh ' // absolute('compare/compile.sh') // ' ' // compilers%items(i)%s, answer)
            text = text // MARK // compilers%items(i)%s // ' ' // kind_of(answer, this) // ' ' // number(answer%status) // ' ' // &
                answer%message // LINE_END // start_of(answer%text) // LINE_END
        end do
        path = folder // '/' // suite // '/' // name
        call make_folder(path(:index(path, '/', back=.true.) - 1))
        call write_file(path, text)
    end subroutine ask_all

    function stated(suite, this) result(answer)
        !! What the suite says about the case.
        character(*), intent(in) :: suite
        type(case_t), intent(in) :: this
        character(len=:), allocatable :: answer
        answer = 'runs'
        if (.not. this%is_run) answer = 'takes'
        if (this%may_fail .or. this%status /= 0) answer = 'stops'
        if ((suite == 'gcc' .or. suite == 'libgomp') .and. .not. shall_be_valid(this)) answer = 'rejects'
        answer = answer // ' ' // number(this%status)
    end function stated

    function kind_of(answer, this) result(word)
        type(answer_t), intent(in) :: answer
        type(case_t), intent(in) :: this
        character(len=:), allocatable :: word
        if (.not. answer%is_translated) then
            word = 'rejects'
            if (answer%status == 77) word = 'option'
            if (contains_str(answer%text, 'breaks down')) word = 'breaks'
            if (contains_str(answer%text, 'Sorry') .or. contains_str(answer%message, 'Sorry')) word = 'lacks'
            if (answer%status == 124) word = 'time'
        else if (.not. this%is_run) then
            word = 'takes'
        else if (answer%status == 124) then
            word = 'time'
        else
            word = 'runs'
            if (answer%status /= 0) word = 'stops'
            if (any(answer%status == [134, 135, 136, 137, 139])) word = 'crashes'
        end if
    end function kind_of

    pure function start_of(text) result(part)
        character(*), intent(in) :: text
        character(len=min(len(text), MOST)) :: part
        part = text
    end function start_of

    ! the table

    subroutine show_table()
        !! `SUITE NAME` per line on the standard input. Equal numbers behind `runs` stand for the same output.
        character(len=1000) :: line
        character(len=:), allocatable :: path, text, more
        integer :: status, at, k
        do
            read (input_unit, '(a)', iostat=status) line
            if (status /= 0) return
            at = index(line, ' ')
            text = ''
            do k = 2, command_argument_count()
                path = argument(k) // '/' // line(:at - 1) // '/' // trim(line(at + 1:))
                if (.not. file_exists(path)) cycle
                call read_file(path, more)
                if (text /= '') more = more(index(more, LINE_END // MARK) + 1:)        ! the suite says the same again
                text = text // more
            end do
            if (text /= '') call show_case(line(:at - 1) // '/' // trim(line(at + 1:)), text)
        end do
    end subroutine show_table

    subroutine show_case(name, text)
        character(*), intent(in) :: name, text
        type :: text_t
            character(len=:), allocatable :: s
        end type text_t
        type(string_list_t) :: lines, words
        type(text_t) :: outputs(20)
        character(len=10) :: kinds(20)
        character(len=:), allocatable :: row
        integer :: i, k, n, group(20), groups
        logical :: is_same, has_edition
        lines = split(text, LINE_END)
        n = 0
        do i = 1, lines%n
            words = split(lines%items(i)%s, ' ')
            if (is_mark(words)) then
                n = n + 1
                kinds(n) = words%items(3)%s
                outputs(n)%s = ''
            else if (n > 0) then
                outputs(n)%s = outputs(n)%s // ' ' // without_marks(lines%items(i)%s)
            end if
        end do
        has_edition = contains_str(lines%items(1)%s, '-std=')      ! which the others do not know
        groups = 0
        group = 0
        do i = 1, n
            if (kinds(i) /= 'runs') cycle
            if (i == 1 .and. outputs(1)%s == '') cycle       ! the suite does not say what it prints
            do k = 1, i - 1
                if (group(k) == 0) cycle
                is_same = outputs(i)%s == outputs(k)%s
                if (.not. is_same) is_same = has_same_words(outputs(i)%s, outputs(k)%s)
                if (is_same) then
                    group(i) = group(k)
                    exit
                end if
            end do
            if (group(i) > 0) cycle
            groups = groups + 1
            group(i) = groups
        end do
        row = name // TAB // trim(merge('edition ', agreement(kinds(2:n), groups), has_edition))
        do i = 1, n
            row = row // TAB // trim(kinds(i))
            if (group(i) > 0) row = row // number(group(i))
        end do
        print '(a)', row
    end subroutine show_case

    pure function is_mark(words)
        !! Programs also print lines that begin with MARK.
        type(string_list_t), intent(in) :: words
        logical :: is_mark
        is_mark = .false.
        if (words%n < 3) return
        if (words%items(1)%s /= trim(MARK)) return
        is_mark = index(' suite ' // ALL // ' ', ' ' // words%items(2)%s // ' ') > 0 .and. words%items(2)%s /= ''
    end function is_mark

    pure function agreement(kinds, groups) result(word)
        !! What the compilers disagree on, without those that lack something or break down.
        character(*), intent(in) :: kinds(:)
        integer, intent(in) :: groups                ! different outputs
        character(len=8) :: word
        logical :: runs, stops
        runs = any(kinds == 'runs')
        stops = any(kinds == 'stops' .or. kinds == 'crashes' .or. kinds == 'time')
        word = 'same'
        if (groups > 1) word = 'output'
        if (runs .and. stops) word = 'status'
        if ((runs .or. stops .or. any(kinds == 'takes')) .and. any(kinds == 'rejects')) word = 'validity'
    end function agreement

    pure function without_marks(text) result(line)
        !! Compilers write complex numbers and the blanks in them in different ways.
        character(*), intent(in) :: text
        character(len=len(text)) :: line
        integer :: i
        line = text
        do i = 1, len(text)
            if (scan(text(i:i), '(),' // TAB) > 0) line(i:i) = ' '
        end do
    end function without_marks

    function argument(k) result(text)
        integer, intent(in) :: k
        character(len=:), allocatable :: text
        integer :: length
        call get_command_argument(k, length=length)
        allocate (character(len=length) :: text)
        call get_command_argument(k, text)
    end function argument

end program compare
