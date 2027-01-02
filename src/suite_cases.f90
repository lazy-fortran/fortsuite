module suite_cases
    !! The programs of a suite with their files and options, from what the suite itself says about them.
    use iso_fortran_env, only: int64
    use fortstd_map, only: str_map_t
    use fortstd_string, only: string_list_t, split, starts_with, ends_with, contains_str, to_lower
    use fortstd_system, only: file_exists, folder_exists
    use test_tools, only: read_file, read_blocks, block_t, files_in, fail, number
    implicit none
    private
    public :: list_cases, read_case, absolute, variable

    character(*), parameter :: LINE_END = new_line('a')
    character(*), parameter :: UTF_8_MARK = char(239) // char(187) // char(191)
    character(*), parameter :: NO_LETTERS = ' $' // LINE_END // '0123456789'                     ! behind d in the first column
    character(*), parameter :: ENDINGS(8) = [character(len=4) :: '.f90', '.F90', '.f', '.F', '.f03', '.f08', '.f95', '.for']
    character(*), parameter :: SOURCES = 'build/sources/'
    character(*), parameter :: FORTFRONT = '../fortfront/test/programs'
    character(*), parameter :: LFORTRAN = SOURCES // 'lfortran/integration_tests'
    character(*), parameter :: FUJITSU = SOURCES // 'fujitsu/Fortran'
    character(*), parameter :: PROGRAM_BLOCK = 'program: ', CALL_START = 'RUN(NAME '

    type, public :: case_t
        character(len=:), allocatable :: name
        character(len=:), allocatable :: folder      ! of the files
        character(len=:), allocatable :: text        ! of the program, if it is no file
        type(string_list_t) :: files                 ! in the order of translation
        type(string_list_t) :: options
        type(string_list_t) :: data                  ! files that the program reads
        character(len=:), allocatable :: input       ! what it reads from the standard input
        character(len=:), allocatable :: output      ! what it prints, if the suite says it, and
        integer :: status = 0                        ! its status then
        logical :: is_run = .true.                   ! otherwise it is only translated
        logical :: may_fail = .false.                ! it ends with an error, and any status but 0 is right
        logical :: is_judged_by_itself = .false.     ! gfortran need not know it: right is an end without error
    end type case_t

contains

    function folder_of(suite) result(folder)
        character(*), intent(in) :: suite
        character(len=:), allocatable :: folder
        select case (suite)
        case ('gcc')
            folder = SOURCES // 'gcc/gcc/testsuite/gfortran.dg'
        case ('libgomp')
            folder = SOURCES // 'gcc/libgomp/testsuite/libgomp.fortran'
        case ('lfortran')
            folder = LFORTRAN
        case ('fortfront')
            folder = FORTFRONT
        case ('fujitsu')
            folder = FUJITSU
        case default
            call fail('unknown suite ' // suite)
        end select
        if (.not. folder_exists(folder)) call fail(folder // ' is missing: sh run.sh fetch, and FortFront beside this folder')
    end function folder_of

    subroutine list_cases(suite, names)
        character(*), intent(in) :: suite
        type(string_list_t), intent(out) :: names
        type(string_list_t) :: files
        type(str_map_t) :: known
        type(block_t), allocatable :: blocks(:)
        type(case_t) :: this
        character(len=:), allocatable :: folder, text, name
        integer :: i, k, at, last
        folder = folder_of(suite)
        select case (suite)
        case ('fortfront')
            call files_in(folder, '.txt', files)
            do i = 1, files%n
                name = files%items(i)%s
                call read_blocks(folder // '/' // name, blocks)
                do k = 1, size(blocks)
                    if (starts_with(blocks(k)%title, PROGRAM_BLOCK)) &
                        call names%push(name(:len(name) - 4) // '/' // case_name(blocks, k))
                end do
            end do
        case ('lfortran')
            call read_file(folder // '/CMakeLists.txt', text)
            at = 1
            do
                call next_call(text, at, last)
                if (at == 0) exit
                call read_call(text(at:last), this)
                if (allocated(this%name)) then
                    if (.not. known%has(this%name)) call names%push(this%name)     ! some calls stand there twice
                    call known%set(this%name, 1_int64)
                end if
                at = last
            end do
        case ('fujitsu')
            call files_in(folder, '', files, with_folders=.true.)
            do i = 1, files%n
                name = files%items(i)%s
                if (.not. is_fortran(name)) cycle
                if (index(name, '/') /= index(name, '/', back=.true.)) name = name(:index(name, '/', back=.true.) - 1)
                if (.not. known%has(name)) call names%push(name)
                call known%set(name, 1_int64)
            end do
        case default
            call files_in(folder, '', files, with_folders=.true.)
            do i = 1, files%n
                name = files%items(i)%s
                if (.not. is_fortran(name) .or. contains_str(name, '/add_sources/')) cycle      ! parts of other programs
                call read_file(folder // '/' // name, text)
                if (.not. is_for_this_machine(text)) cycle
                if (suite == 'gcc') then             ! with several files for the linker's optimiser
                    if (starts_with(name, 'lto/') .and. .not. contains_str(text, 'dg-do ')) cycle
                end if
                call names%push(name)
            end do
        end select
    end subroutine list_cases

    logical function is_for_this_machine(text)
        !! Files for other systems, for the preprocessor and those that belong to another case say so in the line of `dg-do`.
        character(*), intent(in) :: text
        character(*), parameter :: OTHERS(*) = [character(len=20) :: 'dg-do preprocess', 'target skip-all', '{ ! *-*-* }', &
            '{ lp64 && { ! lp64 }', '&& ia32 }', 'target powerpc*-*-* }', 'target { powerpc', 'target { aarch64', &
            'target aarch64', 'target s390', '{  *-*-mingw* }', 'target *-*-cygwin*', '{ offload_device_', &
            'target { offload_device }', 'offload_target_nvptx', 'offload_target_any']
        integer :: first, last, i
        is_for_this_machine = .not. contains_str(text, 'dg-skip-if "" { *-*-* } }')
        first = index(text, 'dg-do ')
        if (first == 0) return
        last = first + index(text(first:), LINE_END) - 1
        if (last < first) last = len(text)
        do i = 1, size(OTHERS)
            if (contains_str(text(first:last), trim(OTHERS(i))) .and. .not. contains_str(text(first:last), '{ ! offload')) &
                is_for_this_machine = .false.
        end do
    end function is_for_this_machine

    subroutine read_case(suite, name, this)
        character(*), intent(in) :: suite, name
        type(case_t), intent(out) :: this
        type(block_t), allocatable :: blocks(:)
        character(len=:), allocatable :: folder, text
        integer :: at, last, k
        folder = folder_of(suite)
        select case (suite)
        case ('fortfront')
            at = index(name, '/')
            call read_blocks(folder // '/' // name(:at - 1) // '.txt', blocks)
            do k = 1, size(blocks)
                if (.not. starts_with(blocks(k)%title, PROGRAM_BLOCK)) cycle
                if (case_name(blocks, k) /= name(at + 1:)) cycle
                this%name = name
                this%folder = folder
                this%text = blocks(k)%text // LINE_END
                call this%options%push('-fcoarray=single')
                exit
            end do
        case ('lfortran')
            call read_file(folder // '/CMakeLists.txt', text)
            at = 1
            do
                call next_call(text, at, last)
                if (at == 0) exit
                if (starts_with(text(at + len(CALL_START):), name)) then
                    call read_call(text(at:last), this)
                    if (allocated(this%name)) then
                        if (this%name == name) exit
                        deallocate (this%name)
                    end if
                end if
                at = last
            end do
        case ('fujitsu')
            call read_fujitsu(name, this)
        case default
            if (file_exists(folder // '/' // name)) call read_directives(suite, folder, name, this)
        end select
        if (.not. allocated(this%name)) call fail(suite // ' has no case ' // name)
        call add_option(suite // '/' // name, this)
    end subroutine read_case

    subroutine add_option(name, this)
        !! An option that the program needs for the output the suite expects, from a line `SUITE/NAME OPTION REASON`.
        character(*), intent(in) :: name
        type(case_t), intent(inout) :: this
        type(string_list_t) :: lines
        character(len=:), allocatable :: text, rest
        integer :: i
        call read_file('options.txt', text)
        lines = split(text, LINE_END)
        do i = 1, lines%n
            if (.not. starts_with(lines%items(i)%s, name // ' ')) cycle
            rest = lines%items(i)%s(len(name) + 2:)
            call this%options%push(rest(:index(rest, ' ') - 1))
        end do
    end subroutine add_option

    function case_name(blocks, k) result(name)
        !! fo allows no blanks and no semicolons in the name of a case, and no name twice.
        type(block_t), intent(in) :: blocks(:)
        integer, intent(in) :: k
        character(len=:), allocatable :: name
        integer :: i, before
        name = blocks(k)%title(len(PROGRAM_BLOCK) + 1:)
        before = 0
        do i = 1, k - 1
            if (blocks(i)%title == blocks(k)%title) before = before + 1
        end do
        do i = 1, len(name)
            if (scan(name(i:i), ' ;*?[]') > 0) name(i:i) = '_'
        end do
        if (before > 0) name = name // '.' // number(before + 1)
    end function case_name

    ! of GCC

    subroutine read_directives(suite, folder, name, this)
        !! Directives of DejaGnu in comments.
        character(*), intent(in) :: suite, folder, name
        type(case_t), intent(out) :: this
        type(string_list_t) :: lines, values, helpers
        character(len=:), allocatable :: text, line
        integer :: k, m, at
        call read_file(folder // '/' // name, text)
        at = index(name, '/', back=.true.)
        this%name = name
        this%folder = folder // '/' // name(:max(0, at - 1))
        this%is_run = suite == 'libgomp'
        if (suite == 'libgomp' .or. starts_with(name, 'gomp/')) call this%options%push('-fopenmp')
        if (suite == 'libgomp') call this%options%push('-I' // absolute(folder // '/../../../include'))    ! as libgomp.exp
        if (starts_with(name, 'goacc/')) call this%options%push('-fopenacc')
        if (suite == 'gcc' .and. .not. contains_str(text, 'dg-options')) call this%options%push('-pedantic-errors')
        lines = split(text, LINE_END)
        do k = 1, lines%n
            line = lines%items(k)%s
            if (.not. contains_str(line, 'dg-')) cycle
            if (contains_str(line, 'dg-do ')) this%is_run = contains_str(line, ' run')
            if (contains_str(line, 'dg-shouldfail')) this%may_fail = .true.
            if (contains_str(line, 'dg-options') .or. contains_str(line, 'dg-additional-options')) then
                if (contains_str(line, 'additional') .and. contains_str(line, 'target')) cycle
                call words_of(quoted(line), values)
                do m = 1, values%n
                    if (is_for_language(values%items(m)%s)) call this%options%push(values%items(m)%s)
                end do
            else if (contains_str(line, 'dg-additional-sources') .or. contains_str(line, 'dg-compile-aux-modules')) then
                call words_of(quoted(line), values)
                do m = 1, values%n
                    if (contains_str(line, 'aux-modules')) then
                        call this%files%push(values%items(m)%s)
                    else
                        call helpers%push(values%items(m)%s)
                    end if
                end do
            end if
        end do
        call this%files%push(name(at + 1:))
        do m = 1, helpers%n
            if (.not. has(this%files, helpers%items(m)%s)) call this%files%push(helpers%items(m)%s)    ! some directives name it too
        end do
        if (contains_str(text, 'fcoarray=lib') .or. contains_str(name, 'coarray')) call this%options%push('-fcoarray=single')
    end subroutine read_directives

    pure function quoted(line) result(part)
        !! Between the first and the last quotation mark, or the word behind the directive.
        character(*), intent(in) :: line
        character(len=:), allocatable :: part
        integer :: first, last
        first = index(line, '"')
        last = index(line, '"', back=.true.)
        if (first == 0 .or. last == first) then
            first = index(line, 'dg-')
            first = first + scan(line(first:), ' ') - 1
            last = first + scan(line(first:) // '}', '}') - 1
        end if
        part = line(first + 1:last - 1)
    end function quoted

    pure logical function is_for_language(option)
        !! Options for warnings, for dumps and for the optimiser say nothing about the program.
        character(*), intent(in) :: option
        character(*), parameter :: STARTS(*) = [character(len=16) :: '-std=', '-fopen', '-D', '-U', '-I', '-fno-automatic', &
            '-frecursive', '-fdefault-', '-finteger-', '-freal-', '-fdec', '-ffree-', '-ffixed-', '-fcheck', '-fbounds', '-finit-', &
            '-fimplicit', '-fcray', '-fall-intrin', '-fallow', '-fbackslash', '-fdollar', '-fno-realloc', '-fconvert', '-frecord', &
            '-fsign', '-fno-sign', '-fmodule-private', '-funsigned', '-fno-range', '-fd-lines', '-ffpe', '-fcoarray=single', '-fmax-', &
            '-Wno-']
        integer :: i
        is_for_language = option == '-cpp' .or. option == '-pedantic-errors' .or. option == '-w'
        do i = 1, size(STARTS)
            if (starts_with(option, trim(STARTS(i)))) is_for_language = .true.
        end do
    end function is_for_language

    ! of Fujitsu

    subroutine read_fujitsu(name, this)
        !! `name` is a file, or a folder whose files are one program. A case without a text to print is only translated.
        character(*), intent(in) :: name
        type(case_t), intent(inout) :: this
        character(len=:), allocatable :: text, stem, stated, value
        type(string_list_t) :: entries, lines, words
        integer :: i, k, at
        at = index(name, '/')
        this%name = name
        if (is_fortran(name)) then
            this%folder = FUJITSU // '/' // name(:at - 1)
            call this%files%push(name(at + 1:))
            stem = name(at + 1:index(name, '.', back=.true.) - 1)
            stated = this%folder // '/' // stem
        else
            this%folder = FUJITSU // '/' // name
            stem = name(at + 1:)
            stated = this%folder // '/Fujitsu-Fortran-' // stem
            call files_in(this%folder, '', entries)
            do i = 1, entries%n
                if (is_fortran(entries%items(i)%s)) call this%files%push(entries%items(i)%s)
            end do
            call sort_by_use(this%folder, this%files)
        end if
        this%is_run = file_exists(stated // '.reference_output')
        if (this%is_run) then
            call read_file(stated // '.reference_output', text)
            at = index(text, 'exit ', back=.true.)
            read (text(at + 5:), *) this%status
            this%output = text(:at - 1)
        end if
        call this%options%push('-fpermissive')       ! which gfortran does not know, so it only warns
        do i = 1, this%files%n                       ! as Flang, for which the suite is written
            call read_file(this%folder // '/' // this%files%items(i)%s, text)
            if (index(text, UTF_8_MARK) == 1) text = text(len(UTF_8_MARK) + 1:)
            if (contains_str(LINE_END // text, LINE_END // '#')) call push_new(this%options, '-cpp')
            if (contains_str(to_lower(text), 'pointer')) call push_new(this%options, '-fcray-pointer')
            do k = 1, len(NO_LETTERS)
                if (contains_str(LINE_END // to_lower(text), LINE_END // 'd' // NO_LETTERS(k:k))) &
                    call push_new(this%options, '-fd-lines-as-comments')
            end do
        end do
        if (file_exists(stated // '.reference_input')) call read_file(stated // '.reference_input', this%input)
        call read_file(this%folder // '/CMakeLists.txt', text)
        lines = split(text, LINE_END)
        at = 0                                       ! where the list of programs with OpenMP begins
        do i = 1, lines%n
            associate (line => lines%items(i)%s)
                if (starts_with(line, 'set(openmp_tests')) at = i
                if (starts_with(line, 'llvm_set_openmp_targets(')) call this%options%push('-fopenmp')
                if (at > 0) then
                    if (trim(adjustl(line)) == stem .or. line == 'set(openmp_tests ALL)') call this%options%push('-fopenmp')
                    if (index(line, ')') > 0) at = 0
                end if
                if (.not. contains_str(line, stem // '.') .and. .not. contains_str(line, '-' // stem // ' ')) cycle
                if (contains_str(line, ' COMPILE_OPTIONS ')) then
                    value = quoted(line)
                    do k = 1, len(value)
                        if (value(k:k) == ';') value(k:k) = ' '
                    end do
                    call words_of(value, words)
                    do k = 1, words%n
                        if (is_for_language(words%items(k)%s)) call this%options%push(words%items(k)%s)
                    end do
                else if (contains_str(line, 'llvm_test_data(')) then
                    call words_of(line(:index(line, ')') - 1), words)
                    do k = 2, words%n
                        call this%data%push(words%items(k)%s)
                    end do
                end if
            end associate
        end do
    end subroutine read_fujitsu

    subroutine push_new(list, word)
        type(string_list_t), intent(inout) :: list
        character(*), intent(in) :: word
        if (.not. has(list, word)) call list%push(word)
    end subroutine push_new

    ! of LFortran

    pure subroutine next_call(text, first, last)
        !! The next `RUN(NAME ...)` from the place `first` on, 0 if there is none.
        character(*), intent(in) :: text
        integer, intent(inout) :: first
        integer, intent(out) :: last
        integer :: at, start
        last = 0
        do
            at = index(text(first:), CALL_START)
            if (at == 0) exit
            first = first + at - 1
            last = first + index(text(first:), ')') - 1
            start = index(text(:first), LINE_END, back=.true.) + 1
            if (last >= first .and. len_trim(text(start:first - 1)) == 0) return     ! not in a comment
            first = first + 1
        end do
        first = 0
    end subroutine next_call

    subroutine read_call(text, this)
        !! `this` has no name if neither gfortran nor LFortran translates the program.
        character(*), intent(in) :: text
        type(case_t), intent(out) :: this
        character(*), parameter :: KEYS(*) = [character(len=24) :: 'NAME', 'FILE', 'LABELS', 'EXTRAFILES', 'EXTRA_ARGS', &
            'GFORTRAN_ARGS', 'INCLUDE_PATH', 'COPY_TO_BIN', 'NUM_IMAGES', 'SHARED_LIBRARY_FILES', 'STATIC_LIBRARY_FILES', 'FAIL', &
            'NO_FAST', 'NO_FAST_MATH', 'NO_DETECT_LEAKS', 'NO_STD_F23', 'NO_LLVM_GOC', 'HOST_STATIC_LIBRARY', &
            'SEPARATE_STATIC_LIBRARY', 'ISOLATE_MODULES']
        type(string_list_t) :: lines, words, extra
        character(len=:), allocatable :: call_text, name, key, file, value
        logical :: is_by_gfortran, is_by_lfortran
        integer :: k
        lines = split(text(5:len(text) - 1), LINE_END)
        call_text = ''
        do k = 1, lines%n
            call_text = call_text // ' ' // without_comment(lines%items(k)%s)
        end do
        call words_of(call_text, words)
        key = ''
        file = ''
        name = ''
        is_by_gfortran = .false.
        is_by_lfortran = .false.
        do k = 1, words%n
            value = words%items(k)%s
            if (any(KEYS == value)) then
                key = value
                if (key == 'FAIL') this%may_fail = .true.
                cycle
            end if
            select case (key)
            case ('NAME')
                name = value
            case ('FILE')
                file = value
            case ('LABELS')
                if (value == 'gfortran') is_by_gfortran = .true.
                if (starts_with(value, 'llvm')) is_by_lfortran = .true.
            case ('EXTRAFILES', 'STATIC_LIBRARY_FILES', 'SHARED_LIBRARY_FILES')
                call extra%push(value)
            case ('GFORTRAN_ARGS')
                call this%options%push(value)
            case ('EXTRA_ARGS')
                if (value == '--cpp') call this%options%push('-cpp')
                if (value == '--fixed-form') call this%options%push('-ffixed-form')
                if (value == '--openmp') call this%options%push('-fopenmp')
            case ('INCLUDE_PATH')
                call this%options%push('-I' // absolute(LFORTRAN // '/' // value))
            end select
        end do
        if (.not. (is_by_gfortran .or. is_by_lfortran)) return
        this%folder = LFORTRAN
        this%is_judged_by_itself = .not. is_by_gfortran
        if (len(file) == 0) file = name
        this%files = extra
        if (.not. is_fortran(file)) then
            do k = 1, 5
                value = trim(ENDINGS(k))
                if (file_exists(LFORTRAN // '/' // file // value)) exit
            end do
            file = file // value
        end if
        call this%files%push(file)
        call sort_by_use(this%folder, this%files)
        call this%options%push('-fcoarray=single')
        this%name = name
    end subroutine read_call

    subroutine sort_by_use(folder, files)
        !! A file with modules stands before those that use them. CMake finds this order itself.
        character(*), intent(in) :: folder
        type(string_list_t), intent(inout) :: files
        type(string_list_t) :: sorted
        type(string_list_t), allocatable :: given(:), needed(:)
        logical, allocatable :: is_done(:)
        integer :: i, k, round
        if (files%n < 2) return
        allocate (given(files%n), needed(files%n), is_done(files%n))
        is_done = .false.
        do i = 1, files%n
            call find_modules(folder // '/' // files%items(i)%s, given(i), needed(i))
        end do
        do round = 1, files%n
            do i = 1, files%n
                if (is_done(i)) cycle
                if (round < files%n .and. any([(.not. is_done(k) .and. k /= i .and. share(needed(i), given(k)), k=1, files%n)])) cycle
                is_done(i) = .true.
                call sorted%push(files%items(i)%s)
            end do
        end do
        files = sorted
    end subroutine sort_by_use

    subroutine find_modules(name, given, needed)
        !! A submodule is `parent:name`, and its parents are needed.
        character(*), intent(in) :: name
        type(string_list_t), intent(out) :: given, needed
        type(string_list_t) :: lines, words
        character(len=:), allocatable :: text, line
        integer :: i, open, close, colon
        if (.not. is_fortran(name) .or. .not. file_exists(name)) return
        call read_file(name, text)
        lines = split(text, LINE_END)
        do i = 1, lines%n
            line = to_lower(adjustl(lines%items(i)%s))
            if (starts_with(line, 'submodule')) then
                open = index(line, '(')
                close = index(line, ')')
                if (close < open .or. open == 0) cycle
                colon = index(line(:close), ':')
                call needed%push(line(open + 1:close - 1))
                if (colon == 0) colon = close
                call given%push(line(open + 1:colon - 1) // ':' // trim(adjustl(line(close + 1:))))
            else if (starts_with(line, 'module ') .or. starts_with(line, 'use ') .or. starts_with(line, 'use,')) then
                if (index(line, '::') > 0) line = 'use ' // adjustl(line(index(line, '::') + 2:))
                line = line // ','
                call words_of(line(index(line, ' '):index(line, ',') - 1), words)
                if (words%n == 0) cycle
                if (starts_with(line, 'use')) call needed%push(words%items(1)%s)
                if (starts_with(line, 'module') .and. words%n == 1) call given%push(words%items(1)%s)
            end if
        end do
    end subroutine find_modules

    logical function share(a, b)
        type(string_list_t), intent(in) :: a, b
        integer :: i
        share = .false.
        do i = 1, a%n
            if (has(b, a%items(i)%s)) share = .true.
        end do
    end function share

    logical function has(list, word)
        type(string_list_t), intent(in) :: list
        character(*), intent(in) :: word
        integer :: i
        has = .false.
        do i = 1, list%n
            if (list%items(i)%s == word) has = .true.
        end do
    end function has

    pure function without_comment(line) result(part)
        character(*), intent(in) :: line
        character(len=:), allocatable :: part
        part = line(:index(line // '#', '#') - 1)
    end function without_comment

    pure logical function is_fortran(name)
        character(*), intent(in) :: name
        integer :: i
        is_fortran = .false.
        do i = 1, size(ENDINGS)
            if (ends_with(to_lower(name), trim(ENDINGS(i)))) is_fortran = .true.
        end do
    end function is_fortran

    subroutine words_of(text, words)
        !! The words between blanks.
        character(*), intent(in) :: text
        type(string_list_t), intent(out) :: words
        type(string_list_t) :: parts
        integer :: i
        parts = split(text, ' ')
        do i = 1, parts%n
            if (len_trim(parts%items(i)%s) > 0) call words%push(trim(parts%items(i)%s))
        end do
    end subroutine words_of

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

end module suite_cases
