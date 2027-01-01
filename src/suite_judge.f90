module suite_judge
    !! One program of a suite with ffc and with gfortran. What gfortran says is kept in build/gfortran, so only the first run is slow.
    !! A program that was right is neither linked nor run again while ffc makes the same object files of it, see find_mark.
    use, intrinsic :: iso_fortran_env, only: int64, real32, real64, real128
    use fortstd_hash, only: sha256_string
    use fortstd_string, only: string_list_t, split, starts_with, ends_with, contains_str, to_lower
    use fortstd_system, only: file_exists
    use suite_cases, only: case_t, list_cases, read_case, absolute, variable
    use test_tools, only: begin, finish, fail, read_file, write_file, make_folder, files_in, run, run_t, number, work
    implicit none
    private
    public :: test_suite, absolute, variable, VERDICTS, VERDICT_FOLDER
    public :: answer_t, ask, has_same_words, has_same_lines, is_unordered, shall_be_valid

    character(*), parameter :: LINE_END = new_line('a'), TAB = achar(9)
    character(*), parameter :: VERDICT_FOLDER = 'build/verdicts/', KEPT = 'build/gfortran/'
    character(*), parameter :: KNOWN = 'build/right/', LIBRARY = 'build/library.txt'
    character(*), parameter :: BREAKDOWN = 'gfortran breaks down'
    character(*), parameter :: THREADS = 'env OMP_NUM_THREADS=4 '
    integer, parameter :: SECONDS = 100                 ! some programs work with arrays of 2 GB

    enum, bind(c)
        enumerator :: RIGHT = 1, OTHER_OUTPUT, WRONG, REJECTED, BROKEN, ACCEPTED_INVALID, OTHER_LINE, NO_JUDGE
    end enum
    character(*), parameter :: VERDICTS(8) = [character(len=15) :: 'right', 'other output', 'wrong', 'rejected', 'broken', &
        'accepts invalid', 'other line', 'no judge']

    type :: answer_t                                 ! of a compiler
        logical :: is_translated = .false.
        logical :: is_reversed = .false.             ! the files in the opposite order
        integer :: status = 0                        ! of the program, or of the compiler
        character(len=:), allocatable :: text        ! what the program prints, or a line `LINE MESSAGE` for each error
        character(len=:), allocatable :: message     ! the first line of the standard error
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
        if (verdict == RIGHT .and. decision /= '' .and. .not. starts_with(decision, 'varies: ')) call fail('is right now, so exceptions.txt need not name it')
        call finish(trim(VERDICTS(verdict)) // ' ' // decision)
    end subroutine test_suite

    subroutine find_exception(name, decision)
        !! Why ffc shall not do what the suite expects, from a line `SUITE/NAME REASON`. Empty if it shall. `varies: ` begins the
        !! reason if chance decides whether the case is right.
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

    function checks_itself(this)
        !! Whether a program of a suite stops with an error at a wrong result.
        type(case_t), intent(in) :: this
        logical :: checks_itself
        character(len=:), allocatable :: text
        integer :: i
        checks_itself = .false.
        if (allocated(this%text)) return
        do i = 1, this%files%n
            call read_file(this%folder // '/' // this%files%items(i)%s, text)
            text = to_lower(text)
            if (contains_str(text, 'stop') .or. contains_str(text, 'abort')) checks_itself = .true.
        end do
    end function checks_itself

    subroutine judge(this, verdict, reason)
        type(case_t), intent(in) :: this
        integer, intent(out) :: verdict
        character(len=:), allocatable, intent(out) :: reason
        character(len=:), allocatable :: folder, command, message, mark
        type(answer_t) :: expected
        type(run_t) :: done
        integer :: at
        logical :: is_right, is_judged_by_itself, has_words, is_of_flang
        reason = ''
        call compare_with_suite(this, is_right, has_words)
        if (is_right) then
            verdict = RIGHT
            return
        end if
        call ask_gfortran(this, expected)
        if (has_words) then                          ! only the blanks of `print *` and the like differ, and gfortran differs more
            is_right = .not. expected%is_translated .or. expected%status /= this%status
            if (.not. is_right) is_right = .not. has_same_words(expected%text, this%output)
            if (is_right) then
                verdict = RIGHT
                return
            end if
        end if
        is_of_flang = contains_str(this%folder, 'fujitsu')     ! written for the extensions of Flang, not all of which gfortran has
        is_judged_by_itself = this%is_judged_by_itself .or. is_of_flang .or. has_no_answer(expected) .or. &
            (.not. expected%is_translated .and. shall_be_valid(this))
        folder = work // '/ffc'
        call make_folder(folder)
        call copy_data(this, folder)
        command = with_files_in(folder) // absolute(variable('FFC', '../ffc/build/ffc/bin')) // '/gfortran -w' // &
            joined(this%options) // language_of(this)
        call find_mark(this, command, files_of(this, folder, expected%is_reversed), expected, folder, mark)
        if (mark /= '') then
            if (file_exists(mark)) then
                verdict = RIGHT
                return
            end if
        end if
        done = run(command // merge(' -o a', ' -c  ', this%is_run) // files_of(this, folder, expected%is_reversed), folder=folder, &
            seconds=SECONDS)
        if (done%status /= 0) then
            call first_error(done%error, at, message)
            verdict = merge(REJECTED, BROKEN, at > 0)
            reason = 'line ' // number(at) // ': ' // message
            if (at == 0) reason = 'status ' // number(done%status) // ' ' // message
            if (at > 0 .and. is_expected(this, at)) then
                verdict = RIGHT                      ! though the installed gfortran does not find it yet
                return
            end if
            if (at == 0 .or. expected%is_translated .or. is_of_flang .or. this%is_judged_by_itself) return
            if (is_judged_by_itself .and. .not. is_named(at, expected%text)) return
            reason = reason // ', gfortran: line ' // first_line(expected%text)
            verdict = merge(RIGHT, OTHER_LINE, first_line(expected%text) == '' .or. is_named(at, expected%text)) ! gfortran can name none
            return
        end if
        verdict = ACCEPTED_INVALID
        reason = 'gfortran: line ' // first_line(expected%text)
        if (.not. (expected%is_translated .or. is_judged_by_itself)) return
        verdict = RIGHT
        reason = ''
        if (.not. this%is_run) return
        done = run(start_of(this) // folder // '/a', input=input_of(this), folder=folder, seconds=SECONDS)
        if (.not. expected%is_translated) then
            is_right = (done%status /= 0) .eqv. this%may_fail
            expected%status = merge(1, 0, this%may_fail)
            expected%text = done%output
        else
            is_right = done%status == expected%status .or. (this%may_fail .and. done%status /= 0 .and. expected%status /= 0)
            if (any(expected%status == [124, 134, 136, 138, 139]) .and. .not. this%may_fail) then
                verdict = NO_JUDGE
                reason = 'gfortran: status ' // number(expected%status)
            end if
        end if
        ! the program checks its results, and gfortran fails
        if ((is_judged_by_itself .or. (verdict == NO_JUDGE .and. checks_itself(this))) .and. &
            .not. this%may_fail .and. done%status == 0 .and. .not. is_right) then
            verdict = RIGHT
            return
        end if
        if (verdict == NO_JUDGE) return
        ! gfortran fails in a program of its own suite
        if (.not. is_right .and. contains_str(this%folder, 'sources/gcc') .and. .not. this%may_fail .and. &
            done%status == 0 .and. checks_itself(this)) return
        if (.not. is_right) then
            verdict = WRONG
            reason = 'status ' // number(done%status) // ' instead of ' // number(expected%status) // ' ' // &
                first_line(done%error(last_start(done%error):)) // ' ' // difference(done%output, expected%text)
            return
        else if (done%output == expected%text) then
            continue
        else if (is_unordered(this) .and. has_same_lines(done%output, expected%text)) then
            continue
        else if (varies(this, expected, done%output)) then
            return                                   ! only chance made it right
        else
            verdict = OTHER_OUTPUT
            reason = difference(done%output, expected%text)
            return
        end if
        if (mark /= '') call write_file(mark, '')
    end subroutine judge

    subroutine find_mark(this, command, files, expected, folder, mark)
        !! The file that says that a program was right with these object files, this library and this answer of gfortran. Empty if the
        !! program always runs: threads can go wrong by chance, and without the name of the library, which run.sh writes, nothing is
        !! known about it.
        type(case_t), intent(in) :: this
        character(*), intent(in) :: command, files, folder
        type(answer_t), intent(in) :: expected
        character(len=:), allocatable, intent(out) :: mark
        character(len=:), allocatable :: key, part
        type(string_list_t) :: objects
        type(run_t) :: done
        integer :: i
        mark = ''
        if (.not. this%is_run .or. has_threads(this) .or. .not. file_exists(LIBRARY)) return
        done = run(command // ' -c' // files, folder=folder, seconds=SECONDS)
        if (done%status /= 0) return
        call read_file(LIBRARY, key)
        call files_in(folder, '.o', objects)
        if (objects%n == 0) return
        do i = 1, objects%n
            call read_file(folder // '/' // objects%items(i)%s, part)
            key = key // objects%items(i)%s // number(len(part)) // LINE_END // part
        end do
        do i = 1, this%data%n
            call read_file(this%folder // '/' // this%data%items(i)%s, part)
            key = key // part
        end do
        call make_folder(KNOWN)
        mark = KNOWN // sha256_string(key // this%name // joined(this%options) // LINE_END // input_of(this) // LINE_END // &
            number(expected%status) // merge('T', 'F', expected%is_translated) // expected%text)
    end subroutine find_mark

    subroutine compare_with_suite(this, is_right, has_words)
        !! `is_right`: ffc does what the suite says itself, so that nobody has to ask gfortran. `has_words`: up to blanks and digits.
        type(case_t), intent(in) :: this
        logical, intent(out) :: is_right, has_words
        character(len=:), allocatable :: folder
        type(run_t) :: done
        is_right = .false.
        has_words = .false.
        if (.not. contains_str(this%folder, 'sources/fujitsu')) return
        folder = work // '/stated'
        call make_folder(folder)
        call copy_data(this, folder)
        done = run(with_files_in(folder) // absolute(variable('FFC', '../ffc/build/ffc/bin')) // '/gfortran -w' // &
            joined(this%options) // merge(' -o a', ' -c  ', this%is_run) // files_of(this, folder, .false.), folder=folder, seconds=SECONDS)
        if (done%status /= 0) return
        is_right = .true.
        if (.not. this%is_run) return
        done = run(start_of(this) // folder // '/a', input=input_of(this), folder=folder, seconds=SECONDS)
        is_right = done%status == this%status .and. done%output == this%output
        if (is_right .or. done%status /= this%status) return
        if (is_unordered(this)) is_right = has_same_lines(done%output, this%output)
        has_words = has_same_words(done%output, this%output)
    end subroutine compare_with_suite

    logical function has_same_words(a, b)
        !! Without regard to blanks, ends of lines and the digits behind those that a number of its kind has.
        character(*), intent(in) :: a, b
        type(string_list_t) :: words, others
        integer :: i
        words = split(squeezed(in_one_line(a)), ' ')
        others = split(squeezed(in_one_line(b)), ' ')
        has_same_words = words%n == others%n
        if (.not. has_same_words) return
        do i = 1, words%n
            if (.not. is_same_number(words%items(i)%s, others%items(i)%s)) then
                has_same_words = .false.
                return
            end if
        end do
    end function has_same_words

    pure function in_one_line(text) result(line)
        character(*), intent(in) :: text
        character(len=len(text)) :: line
        integer :: i
        line = text
        do i = 1, len(text)
            if (line(i:i) == LINE_END) line(i:i) = ' '
        end do
    end function in_one_line

    pure logical function is_same_number(a, b)
        !! The same word, or a number that is the same in the kind with as many digits as `a` has, which ffc wrote.
        character(*), intent(in) :: a, b
        real(real128) :: x, y
        integer :: status(2), digits, i
        is_same_number = a == b
        if (is_same_number .or. scan(a, '.') == 0 .or. scan(b, '.') == 0) return
        if (verify(a, '0123456789+-.E') > 0 .or. verify(b, '0123456789+-.E') > 0) return
        read (a, *, iostat=status(1)) x
        read (b, *, iostat=status(2)) y
        if (any(status /= 0)) return
        digits = 0
        do i = 1, len(a)
            if (a(i:i) == 'E') exit
            if (scan(a(i:i), '0123456789') > 0) digits = digits + 1
        end do
        if (digits <= 10) then
            is_same_number = abs(real(x, real32) - real(y, real32)) <= 2 * spacing(real(x, real32))
        else if (digits <= 19) then
            is_same_number = abs(real(x, real64) - real(y, real64)) <= 2 * spacing(real(x, real64))
        else
            is_same_number = abs(x - y) <= 4 * spacing(x)
        end if
    end function is_same_number

    function input_of(this) result(text)
        type(case_t), intent(in) :: this
        character(len=:), allocatable :: text
        text = ''
        if (allocated(this%input)) text = this%input
    end function input_of

    subroutine copy_data(this, folder)
        type(case_t), intent(in) :: this
        character(*), intent(in) :: folder
        character(len=:), allocatable :: text
        integer :: i
        do i = 1, this%data%n
            call read_file(this%folder // '/' // this%data%items(i)%s, text)
            call write_file(folder // '/' // this%data%items(i)%s, text)
        end do
    end subroutine copy_data

    logical function is_named(at, errors)
        !! One of the errors stands at this line.
        integer, intent(in) :: at
        character(*), intent(in) :: errors
        is_named = starts_with(errors, number(at) // ' ') .or. contains_str(errors, LINE_END // number(at) // ' ')
    end function is_named

    logical function is_expected(this, at)
        !! The program of GCC says that it has a mistake in this line.
        type(case_t), intent(in) :: this
        integer, intent(in) :: at
        character(len=:), allocatable :: text
        type(string_list_t) :: lines
        integer :: i, k
        is_expected = .false.
        if (at < 1 .or. .not. contains_str(this%folder, 'sources/gcc') .or. allocated(this%text)) return
        do i = 1, this%files%n                       ! the others are modules that it uses
            if (.not. ends_with(this%name, this%files%items(i)%s)) cycle
            call read_file(this%folder // '/' // this%files%items(i)%s, text)
            lines = split(text, LINE_END)
            do k = 1, lines%n
                if (contains_str(lines%items(k)%s, 'dg-error')) is_expected = is_expected .or. stated_line(lines%items(k)%s, k) == at
            end do
        end do
    end function is_expected

    pure integer function stated_line(line, at)
        !! Of `{ dg-error "text" "" { target *-*-* } .-2 }`, or of the same with 12 instead of .-2. Otherwise the error is in this line.
        character(*), intent(in) :: line
        integer, intent(in) :: at
        character(len=:), allocatable :: word
        integer :: last
        stated_line = at
        last = index(line, '}', back=.true.)
        if (last < 3) return
        word = trim(line(:last - 1))
        word = word(index(word, ' ', back=.true.) + 1:)
        if (starts_with(word, '.-') .or. starts_with(word, '.+')) then
            if (len(word) == 2 .or. verify(word(3:), '0123456789') > 0) return
            read (word(2:), *) stated_line
            stated_line = at + stated_line
        else if (word /= '' .and. verify(word, '0123456789') == 0) then
            read (word, *) stated_line
        end if
    end function stated_line

    logical function shall_be_valid(this)
        !! Whether a program of GCC expects no error, so that the installed gfortran only lacks something. Without the files that
        !! a case consists of nobody can say it.
        type(case_t), intent(in) :: this
        character(len=:), allocatable :: text
        integer :: i
        shall_be_valid = contains_str(this%folder, 'sources/gcc') .and. .not. allocated(this%text)
        do i = 1, this%files%n
            if (.not. file_exists(this%folder // '/' // this%files%items(i)%s)) cycle
            call read_file(this%folder // '/' // this%files%items(i)%s, text)
            if (contains_str(text, 'dg-error') .or. contains_str(text, 'dg-excess-errors') .or. contains_str(text, 'dg-message') .or. &
                contains_str(text, 'dg-ice') .or. contains_str(text, 'dg-regexp') .or. contains_str(text, 'dg-begin-multiline')) shall_be_valid = .false.
        end do
    end function shall_be_valid

    pure logical function has_no_answer(expected)
        !! Whether gfortran rejects the program because this processor has no reals of 10 bytes, which ffc has everywhere, or breaks
        !! down.
        type(answer_t), intent(in) :: expected
        has_no_answer = .not. expected%is_translated .and. (index(expected%text, 'ind 10 not supported') > 0 .or. &
            index(expected%text, 'Invalid real kind 10 ') > 0 .or. index(expected%text, 'REAL*10 not supported') > 0 .or. &
            index(expected%text, BREAKDOWN) > 0)
    end function has_no_answer

    function with_files_in(folder) result(words)
        !! In front of a compiler. What it leaves when the time is up goes away with the folder.
        character(*), intent(in) :: folder
        character(len=:), allocatable :: words
        words = 'env BLOCKS=2000000 TMPDIR=' // folder // ' sh ' // absolute('limited.sh') // ' '
    end function with_files_in

    function start_of(this) result(command)
        !! In front of the program. fo sets one thread, with which no mistake of OpenMP can be seen.
        type(case_t), intent(in) :: this
        character(len=:), allocatable :: command
        command = 'sh ' // absolute('limited.sh') // ' '
        if (has_threads(this)) command = command // THREADS
    end function start_of

    logical function has_threads(this)
        type(case_t), intent(in) :: this
        has_threads = contains_str(joined(this%options), '-fopenmp')
    end function has_threads

    logical function is_unordered(this)
        !! C and Fortran have buffers of their own, and threads print when they are ready.
        type(case_t), intent(in) :: this
        integer :: i
        is_unordered = has_threads(this)
        do i = 1, this%files%n
            if (ends_with(this%files%items(i)%s, '.c')) is_unordered = .true.
        end do
    end function is_unordered

    logical function varies(this, expected, got)
        !! Whether gfortran prints something else too, wherever `got` is different: times, numbers of processes, folders and
        !! variables without a value. These get one here.
        type(case_t), intent(in) :: this
        type(answer_t), intent(in) :: expected
        character(*), intent(in) :: got
        character(len=:), allocatable :: folder
        type(string_list_t) :: a, b, c
        type(run_t) :: done
        integer :: i
        varies = .false.
        folder = work // '/again'
        call make_folder(folder)
        call copy_data(this, folder)
        done = run(with_files_in(folder) // 'gfortran -w -O2 -finit-integer=77 -finit-real=inf -finit-character=66 -finit-derived' // &
            joined(this%options) // ' -o a' // files_of(this, folder, expected%is_reversed), folder=folder, seconds=50)
        if (done%status /= 0) return
        done = run(start_of(this) // folder // '/a', input=input_of(this), folder=folder, seconds=SECONDS)
        a = split(expected%text, LINE_END)
        b = split(done%output, LINE_END)
        c = split(got, LINE_END)
        if (a%n /= b%n .or. a%n /= c%n) return
        do i = 1, a%n
            if (.not. words_vary(a%items(i)%s, b%items(i)%s, c%items(i)%s)) return
        end do
        varies = .true.
    end function varies

    logical function words_vary(a, b, got)
        !! Each word of `got` is that of `a`, or `a` and `b` differ there.
        character(*), intent(in) :: a, b, got
        type(string_list_t) :: words(3)
        integer :: i
        words_vary = got == a
        if (words_vary) return
        words = [split(squeezed(a), ' '), split(squeezed(b), ' '), split(squeezed(got), ' ')]
        words_vary = a /= b
        if (.not. words_vary .and. abs(len_trim(got) - len_trim(a)) > 2) return    ! integers of another kind
        if (any(words%n /= words(1)%n)) return
        words_vary = .true.
        do i = 1, words(1)%n
            if (are_close(words(3)%items(i)%s, words(1)%items(i)%s)) cycle
            if (words(1)%items(i)%s == words(2)%items(i)%s) words_vary = .false.
        end do
    end function words_vary

    pure logical function are_close(a, b)
        !! The same number up to the last two of its digits. Elementary functions of gfortran are not rounded correctly.
        character(*), intent(in) :: a, b
        integer, parameter :: own_digits(*) = [9, 17, 21, 36]        ! of the kinds 4, 8, 10 and 16
        integer :: i, first, digits
        real(real128) :: x, y
        integer :: status(2)
        are_close = a == b
        if (are_close .or. scan(b, '.') == 0 .or. scan(b, '123456789') == 0) return
        if (verify(a, '0123456789+-.E') > 0 .or. verify(b, '0123456789+-.E') > 0) return
        digits = 0
        first = scan(b, '123456789')
        do i = first, len(b)
            if (scan(b(i:i), 'E+-') > 0) exit
            if (b(i:i) /= '.') digits = digits + 1
        end do
        if (digits < 7 .or. abs(len(a) - len(b)) > 1) return        ! as many digits, so the same kind
        do i = 1, size(own_digits)                   ! gfortran writes one more for some numbers
            if (digits == own_digits(i) + 1) digits = own_digits(i)
        end do
        read (a, *, iostat=status(1)) x
        read (b, *, iostat=status(2)) y
        if (any(status /= 0)) return
        are_close = abs(x - y) <= abs(y) * 10.0_real128**(3 - digits)
    end function are_close

    pure function squeezed(line) result(text)
        !! One blank between the words.
        character(*), intent(in) :: line
        character(len=:), allocatable :: text
        character(len=len(line)) :: words
        integer :: i, n
        n = 0
        do i = 1, len(line)
            if (scan(line(i:i), ' (),') == 0) then           ! complex numbers become two
                n = n + 1
                words(n:n) = line(i:i)
            else if (n > 0) then
                if (words(n:n) == ' ') cycle
                n = n + 1
                words(n:n) = ' '
            end if
        end do
        text = trim(words(:n))
    end function squeezed

    logical function has_same_lines(a, b)
        !! In any order.
        character(*), intent(in) :: a, b
        type(string_list_t) :: lines, others
        logical, allocatable :: is_taken(:)
        integer :: i, k
        lines = split(a, LINE_END)
        others = split(b, LINE_END)
        has_same_lines = .false.
        if (lines%n /= others%n) return
        allocate (is_taken(others%n), source=.false.)
        do i = 1, lines%n
            do k = 1, others%n
                if (.not. is_taken(k) .and. lines%items(i)%s == others%items(k)%s) exit
            end do
            if (k > others%n) return
            is_taken(k) = .true.
        end do
        has_same_lines = .true.
    end function has_same_lines

    subroutine ask_gfortran(this, answer)
        type(case_t), intent(in) :: this
        type(answer_t), intent(out) :: answer
        character(len=:), allocatable :: options, key, part
        type(run_t) :: done
        integer :: i
        logical :: is_kept
        done = run('gfortran -dumpfullversion')
        key = done%output
        options = ' -w' // joined(this%options)
        key = key // this%name // options // merge('r', 'c', this%is_run)
        if (this%is_run .and. has_threads(this)) key = key // THREADS
        if (allocated(this%text)) key = key // this%text
        if (allocated(this%input)) key = key // this%input
        do i = 1, this%files%n
            if (.not. file_exists(this%folder // '/' // this%files%items(i)%s)) cycle
            call read_file(this%folder // '/' // this%files%items(i)%s, part)
            key = key // part
        end do
        call read_kept(sha256_string(key), answer, is_kept)          ! what older versions kept is right for a valid program
        if (is_kept .and. answer%is_translated) return
        key = sha256_string(key // ' both places')
        call read_kept(key, answer, is_kept)
        if (is_kept .and. (answer%is_translated .or. .not. answer%is_reversed)) return
        call ask(this, 'gfortran', answer)
        call make_folder(KEPT)
        call write_file(KEPT // key // '.' // work(index(work, '-', back=.true.) + 1:), &
            merge('T', 'F', answer%is_translated) // ' ' // merge('1', '0', answer%is_reversed) // ' ' // number(answer%status) // &
            LINE_END // answer%text)
        done = run('mv ' // KEPT // key // '.' // work(index(work, '-', back=.true.) + 1:) // ' ' // KEPT // key)
    end subroutine ask_gfortran

    subroutine ask(this, compiler, answer)
        !! What a compiler with the options of gfortran, and its program, say.
        type(case_t), intent(in) :: this
        character(*), intent(in) :: compiler         ! a command
        type(answer_t), intent(out) :: answer
        character(len=:), allocatable :: folder
        type(run_t) :: done
        integer :: attempt
        folder = work // '/answer'
        done = run('rm -rf ' // folder)              ! another compiler left its modules
        call make_folder(folder)
        call copy_data(this, folder)
        do attempt = 0, 2                                    ! the mistakes are those in the first order
            answer%is_reversed = attempt == 1
            done = run(with_files_in(folder) // compiler // ' -w' // joined(this%options) // merge(' -o a', ' -c  ', this%is_run) // &
                files_of(this, folder, answer%is_reversed), folder=folder, seconds=50)
            if (done%status == 0 .or. this%files%n < 2) exit
        end do
        answer%is_translated = done%status == 0
        answer%status = done%status
        answer%message = first_line(done%error)
        if (.not. answer%is_translated) then
            answer%text = all_errors(done%error)
            if ((answer%text == '' .or. lacks_something(answer%text)) .and. (contains_str(done%error, 'internal compiler error') .or. &
                contains_str(done%error, 'sorry, ') .or. contains_str(done%error, 'Sorry, ') .or. &
                contains_str(done%error, 'Sorry: ') .or. &
                contains_str(done%error, 'is not available for') .or. &
                contains_str(done%error, '-mcmodel='))) answer%text = answer%text // BREAKDOWN // LINE_END
        else if (this%is_run) then
            done = run(start_of(this) // folder // '/a', input=input_of(this), folder=folder, seconds=SECONDS)
            answer%status = done%status
            answer%text = done%output
            answer%message = first_line(done%error)
        else
            answer%text = ''
        end if
    end subroutine ask

    logical function lacks_something(errors)
        !! Whether gfortran calls nothing a mistake, but is sorry for each error, since it does not have that yet.
        character(*), intent(in) :: errors
        type(string_list_t) :: lines
        integer :: i
        lines = split(errors, LINE_END)
        lacks_something = lines%n > 0
        do i = 1, lines%n
            if (lines%items(i)%s == '') cycle
            if (.not. contains_str(lines%items(i)%s, ' Sorry')) lacks_something = .false.
        end do
    end function lacks_something

    subroutine read_kept(key, answer, is_kept)
        character(*), intent(in) :: key
        type(answer_t), intent(inout) :: answer
        logical, intent(out) :: is_kept
        character(len=:), allocatable :: text
        integer :: order
        is_kept = file_exists(KEPT // key)
        if (.not. is_kept) return
        call read_file(KEPT // key, text)
        read (text(:index(text, LINE_END) - 1), *) answer%is_translated, order, answer%status
        answer%is_reversed = order == 1
        answer%text = text(index(text, LINE_END) + 1:)
    end subroutine read_kept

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
        !! A line `LINE MESSAGE` for each place of each error. The message stands behind the place `NAME:LINE:COLUMN:` or some lines
        !! further down. With (1) and (2) in it there are two places, which the lines of the source between them show. Either of the
        !! two statements can be called the mistake.
        character(*), intent(in) :: text
        character(len=:), allocatable :: errors, line, rest
        type(string_list_t) :: lines
        integer :: i, at, shown, other
        errors = ''
        lines = split(text, LINE_END)
        at = 0
        shown = 0
        other = 0
        do i = 1, lines%n
            line = lines%items(i)%s
            if (starts_with(line, ' ')) then
                call read_shown(line, shown, other)
                cycle
            end if
            call read_place(line, at, rest)
            if (starts_with(rest, 'error: ')) rest = 'Error: ' // rest(8:)
            if (starts_with(line, 'Error: ') .or. starts_with(line, 'Fatal Error: ')) rest = line
            if (at > 0 .and. contains_str(rest, 'Error: ')) then
                rest = rest(index(rest, 'Error: ') + 7:) // LINE_END
                errors = errors // number(at) // ' ' // rest
                if (other > 0 .and. other /= at .and. contains_str(rest, '(2)')) errors = errors // number(other) // ' ' // rest
            end if
            if (contains_str(line, 'Error: ') .or. contains_str(line, 'Warning: ')) other = 0
        end do
    end function all_errors

    subroutine read_shown(line, shown, other)
        !! The message shows `  12 | end`, and below it `     |  2`. `shown`: the line of the source, `other`: that of the 2.
        character(*), intent(in) :: line
        integer, intent(inout) :: shown, other
        integer :: bar
        bar = index(line, '|')
        if (bar < 2) return
        if (line(:bar - 1) == '') then
            if (verify(line(bar + 1:), ' 12') == 0 .and. scan(line(bar + 1:), '2') > 0) other = shown
        else if (verify(line(:bar - 1), ' 0123456789') == 0) then
            read (line(:bar - 1), *) shown
        end if
    end subroutine read_shown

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
        if (max(len(got, int64), len(expected, int64)) > huge(i)) then
            text = 'another text of more than 2 GB'
            return
        end if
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
