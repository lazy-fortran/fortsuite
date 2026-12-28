module suite_judge
    !! One program of a suite with ffc and with gfortran. What gfortran says is kept in build/gfortran, so only the first run is slow.
    use fortstd_hash, only: sha256_string
    use fortstd_string, only: string_list_t, split, starts_with, ends_with, contains_str, to_lower
    use fortstd_system, only: file_exists
    use suite_cases, only: case_t, list_cases, read_case
    use test_tools, only: begin, finish, fail, read_file, write_file, make_folder, run, run_t, number, work
    implicit none
    private
    public :: test_suite, absolute, variable, VERDICTS, VERDICT_FOLDER

    character(*), parameter :: LINE_END = new_line('a'), TAB = achar(9)
    character(*), parameter :: LIMIT = 'prlimit --as=16000000000 --fsize=100000000 --core=0 '
    character(*), parameter :: VERDICT_FOLDER = 'build/verdicts/', KEPT = 'build/gfortran/'
    integer, parameter :: SECONDS = 20

    enum, bind(c)
        enumerator :: RIGHT = 1, OTHER_OUTPUT, WRONG, REJECTED, BROKEN, ACCEPTED_INVALID, OTHER_LINE, NO_JUDGE
    end enum
    character(*), parameter :: VERDICTS(8) = [character(len=15) :: 'right', 'other output', 'wrong', 'rejected', 'broken', &
        'accepts invalid', 'other line', 'no judge']

    type :: answer_t                                 ! of gfortran
        logical :: is_translated = .false.
        logical :: is_reversed = .false.             ! the files in the opposite order
        integer :: status = 0
        character(len=:), allocatable :: text        ! what the program prints, or a line `LINE MESSAGE` for each error
    end type answer_t

contains

    subroutine test_suite(suite)
        !! The protocol of fo: names the cases, or runs one.
        character(*), intent(in) :: suite
        type(string_list_t) :: names
        type(case_t) :: this
        character(len=:), allocatable :: name, reason, decision
        integer :: verdict, i
        name = variable('FO_TEST_CASE', '')
        if (name == '') then
            if (variable('FO_TEST_LIST', '') == '') call fail('fo runs this program: fo test')
            call list_cases(suite, names)
            do i = 1, names%n
                print '(2a)', 'fo-case ', names%items(i)%s
            end do
            return
        end if
        call begin()
        call read_case(suite, name, this)
        call judge(this, verdict, reason)
        call make_folder(VERDICT_FOLDER // suite // '/' // name(:index(name, '/', back=.true.)))
        call write_file(VERDICT_FOLDER // suite // '/' // name, trim(VERDICTS(verdict)) // TAB // reason // LINE_END)
        call find_exception(suite // '/' // name, decision)
        if (verdict /= RIGHT .and. decision == '') call fail(trim(VERDICTS(verdict)) // ': ' // reason)
        if (verdict == RIGHT .and. decision /= '') call fail('is right now, so exceptions.txt need not name it')
        call finish(trim(VERDICTS(verdict)) // ' ' // decision)
    end subroutine test_suite

    subroutine find_exception(name, decision)
        !! Why ffc shall not do what the suite expects, from a line `SUITE/NAME REASON`. Empty if it shall.
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: decision
        type(string_list_t) :: lines
        character(len=:), allocatable :: text
        integer :: i
        decision = ''
        call read_file('exceptions.txt', text)
        lines = split(text, LINE_END)
        do i = 1, lines%n
            if (starts_with(lines%items(i)%s, name // ' ')) decision = lines%items(i)%s(len(name) + 2:)
        end do
    end subroutine find_exception

    subroutine judge(this, verdict, reason)
        type(case_t), intent(in) :: this
        integer, intent(out) :: verdict
        character(len=:), allocatable, intent(out) :: reason
        character(len=:), allocatable :: folder, command, message
        type(answer_t) :: expected
        type(run_t) :: done
        integer :: at
        logical :: is_right
        reason = ''
        call ask_gfortran(this, expected)
        folder = work // '/ffc'
        call make_folder(folder)
        command = absolute(variable('FFC', '../ffc/build/ffc/bin')) // '/gfortran' // joined(this%options) // language_of(this)
        done = run(command // merge(' -o a', ' -c  ', this%is_run) // files_of(this, folder, expected%is_reversed), folder=folder, &
            seconds=SECONDS)
        if (done%status /= 0) then
            call first_error(done%error, at, message)
            verdict = merge(REJECTED, BROKEN, at > 0)
            reason = 'line ' // number(at) // ': ' // message
            if (at == 0) reason = 'status ' // number(done%status) // ' ' // message
            if (at == 0 .or. expected%is_translated .or. this%is_judged_by_itself) return
            reason = reason // ', gfortran: line ' // first_line(expected%text)
            verdict = merge(RIGHT, OTHER_LINE, starts_with(expected%text, number(at) // ' ') .or. &
                contains_str(expected%text, LINE_END // number(at) // ' '))
            return
        end if
        verdict = ACCEPTED_INVALID
        reason = 'gfortran: line ' // first_line(expected%text)
        if (.not. (expected%is_translated .or. this%is_judged_by_itself)) return
        verdict = RIGHT
        reason = ''
        if (.not. this%is_run) return
        done = run(LIMIT // folder // '/a', folder=folder, seconds=SECONDS)
        if (.not. expected%is_translated) then
            is_right = (done%status /= 0) .eqv. this%may_fail
            expected%status = merge(1, 0, this%may_fail)
            expected%text = done%output
        else
            is_right = done%status == expected%status .or. (this%may_fail .and. done%status /= 0 .and. expected%status /= 0)
            if (any(expected%status == [124, 134, 136, 139]) .and. .not. this%may_fail) then
                verdict = NO_JUDGE
                reason = 'gfortran: status ' // number(expected%status)
            end if
        end if
        ! the program checks its results, and gfortran fails
        if (this%is_judged_by_itself .and. .not. this%may_fail .and. done%status == 0 .and. .not. is_right) then
            verdict = RIGHT
            return
        end if
        if (verdict == NO_JUDGE) return
        if (.not. is_right) then
            verdict = WRONG
            reason = 'status ' // number(done%status) // ' instead of ' // number(expected%status) // ' ' // &
                first_line(done%error(last_start(done%error):)) // ' ' // difference(done%output, expected%text)
        else if (done%output /= expected%text) then
            verdict = OTHER_OUTPUT
            reason = difference(done%output, expected%text)
        end if
    end subroutine judge

    subroutine ask_gfortran(this, answer)
        type(case_t), intent(in) :: this
        type(answer_t), intent(out) :: answer
        character(len=:), allocatable :: options, text, folder, key, part
        type(run_t) :: done
        integer :: i, attempt, order
        done = run('gfortran -dumpfullversion')
        key = done%output
        options = ' -w' // joined(this%options)
        key = key // this%name // options // merge('r', 'c', this%is_run)
        if (allocated(this%text)) key = key // this%text
        do i = 1, this%files%n
            if (.not. file_exists(this%folder // '/' // this%files%items(i)%s)) cycle
            call read_file(this%folder // '/' // this%files%items(i)%s, part)
            key = key // part
        end do
        key = sha256_string(key)
        if (file_exists(KEPT // key)) then
            call read_file(KEPT // key, text)
            read (text(:index(text, LINE_END) - 1), *) answer%is_translated, order, answer%status
            answer%is_reversed = order == 1
            answer%text = text(index(text, LINE_END) + 1:)
            return
        end if
        folder = work // '/gfortran'
        call make_folder(folder)
        do attempt = 0, 1
            answer%is_reversed = attempt == 1
            done = run('gfortran' // options // merge(' -o a', ' -c  ', this%is_run) // &
                files_of(this, folder, answer%is_reversed), folder=folder, seconds=50)
            if (done%status == 0 .or. this%files%n < 2) exit
        end do
        answer%is_translated = done%status == 0
        if (.not. answer%is_translated) then
            answer%text = all_errors(done%error)
        else if (this%is_run) then
            done = run(LIMIT // folder // '/a', folder=folder, seconds=SECONDS)
            answer%status = done%status
            answer%text = done%output
        else
            answer%text = ''
        end if
        call make_folder(KEPT)
        call write_file(KEPT // key // '.' // work(index(work, '-', back=.true.) + 1:), &
            merge('T', 'F', answer%is_translated) // ' ' // merge('1', '0', answer%is_reversed) // ' ' // number(answer%status) // &
            LINE_END // answer%text)
        done = run('mv ' // KEPT // key // '.' // work(index(work, '-', back=.true.) + 1:) // ' ' // KEPT // key)
    end subroutine ask_gfortran

    function files_of(this, folder, is_reversed) result(names)
        !! With a blank in front of each. A program that is no file gets one in `folder`.
        type(case_t), intent(in) :: this
        character(*), intent(in) :: folder
        logical, intent(in) :: is_reversed
        character(len=:), allocatable :: names, name
        integer :: i
        names = ''
        if (allocated(this%text)) then
            call write_file(folder // '/a.f90', this%text)
            names = ' a.f90'
        end if
        do i = 1, this%files%n
            name = absolute(this%folder // '/' // this%files%items(merge(this%files%n + 1 - i, i, is_reversed))%s)
            if (file_exists(name)) names = names // ' ' // name
        end do
    end function files_of

    function language_of(this) result(option)
        !! LFortran writes templates in its own way, which ffc reads as a language of its own.
        type(case_t), intent(in) :: this
        character(len=:), allocatable :: option, text
        integer :: i
        option = ''
        do i = 1, this%files%n
            if (.not. file_exists(this%folder // '/' // this%files%items(i)%s)) cycle
            call read_file(this%folder // '/' // this%files%items(i)%s, text)
            text = to_lower(text)
            if (contains_str(text, 'end template') .or. contains_str(text, 'template function') .or. &
                contains_str(text, 'template subroutine') .or. contains_str(text, 'end requirement')) option = ' -std=lfortran'
        end do
    end function language_of

    ! messages

    subroutine first_error(text, at, message)
        !! `at`: the line in the source, 0 if the text names none.
        character(*), intent(in) :: text
        integer, intent(out) :: at
        character(len=:), allocatable, intent(out) :: message
        character(len=:), allocatable :: errors
        errors = all_errors(text)
        at = 0
        message = first_line(text)
        if (errors == '') return
        read (errors(:index(errors, ' ') - 1), *) at
        message = first_line(errors(index(errors, ' ') + 1:))
    end subroutine first_error

    function all_errors(text) result(errors)
        !! A line `LINE MESSAGE` for each. The message stands behind the place `NAME:LINE:COLUMN:` or some lines further down.
        character(*), intent(in) :: text
        character(len=:), allocatable :: errors, line, rest
        type(string_list_t) :: lines
        integer :: i, at
        errors = ''
        lines = split(text, LINE_END)
        at = 0
        do i = 1, lines%n
            line = lines%items(i)%s
            if (starts_with(line, ' ')) cycle            ! the source
            call read_place(line, at, rest)
            if (starts_with(rest, 'error: ')) rest = 'Error: ' // rest(8:)
            if (starts_with(line, 'Error: ') .or. starts_with(line, 'Fatal Error: ')) rest = line
            if (at > 0 .and. contains_str(rest, 'Error: ')) &
                errors = errors // number(at) // ' ' // rest(index(rest, 'Error: ') + 7:) // LINE_END
        end do
    end function all_errors

    subroutine read_place(line, at, rest)
        !! `at` stays if the line does not begin with a place.
        character(*), intent(in) :: line
        integer, intent(inout) :: at
        character(len=:), allocatable, intent(out) :: rest
        integer :: first, second, third
        rest = ''
        first = index(line, ':')
        if (first < 2) return
        second = first + index(line(first + 1:), ':')
        if (second <= first + 1) return
        if (verify(line(first + 1:second - 1), '0123456789') > 0) return
        read (line(first + 1:second - 1), *) at
        third = second + index(line(second + 1:), ':')
        if (third > second) rest = trim(adjustl(line(third + 1:)))
    end subroutine read_place

    ! texts

    function joined(list) result(text)
        type(string_list_t), intent(in) :: list
        character(len=:), allocatable :: text
        integer :: i
        text = ''
        do i = 1, list%n
            text = text // ' ' // list%items(i)%s
        end do
    end function joined

    function absolute(path) result(name)
        character(*), intent(in) :: path
        character(len=:), allocatable :: name
        name = path
        if (.not. starts_with(path, '/')) name = variable('PWD', '.') // '/' // path
    end function absolute

    function variable(name, default) result(value)
        !! Of the environment.
        character(*), intent(in) :: name, default
        character(len=:), allocatable :: value
        integer :: length, status
        call get_environment_variable(name, length=length, status=status)
        value = default
        if (status /= 0 .or. length == 0) return
        deallocate (value)
        allocate (character(len=length) :: value)
        call get_environment_variable(name, value)
    end function variable

    pure function first_line(text) result(line)
        character(*), intent(in) :: text
        character(len=min(index(text // LINE_END, LINE_END) - 1, 200)) :: line
        line = text
    end function first_line

    pure integer function last_start(text)
        !! Where the last line begins.
        character(*), intent(in) :: text
        last_start = index(text(:max(0, len(text) - 1)), LINE_END, back=.true.) + 1
    end function last_start

    function difference(got, expected) result(text)
        !! The first line that differs.
        character(*), intent(in) :: got, expected
        character(len=:), allocatable :: text
        type(string_list_t) :: a, b
        integer :: i
        text = ''
        a = split(got, LINE_END)
        b = split(expected, LINE_END)
        do i = 1, max(a%n, b%n)
            if (i > a%n) then
                text = 'line ' // number(i) // ' is missing: ' // first_line(b%items(i)%s)
            else if (i > b%n) then
                text = 'line ' // number(i) // ' is too much: ' // first_line(a%items(i)%s)
            else if (a%items(i)%s /= b%items(i)%s .or. len(a%items(i)%s) /= len(b%items(i)%s)) then
                text = 'line ' // number(i) // ': "' // first_line(a%items(i)%s) // '" instead of "' // first_line(b%items(i)%s) // '"'
            end if
            if (text /= '') return
        end do
    end function difference

end module suite_judge
