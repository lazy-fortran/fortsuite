# Programs on which compilers disagree

Small programs, most of them reduced from programs of the test suites. They ran on Linux x86-64 with gfortran 13.5, 14.4, 15.3 and 16.2, flang 22.1.8 and 23.1.7, ifx 2026.2.0, nvfortran 26.11 and LFortran 0.71.0, all without optimization options. Programs with OpenMP directives had OpenMP switched on and four threads.

## Programs with a right answer

ffc gives the right answer for all of them. "Rejected" stands for an error message, "internal error" for a crash of the compiler.

| Program | Right | Other results | Issue |
|---|---|---|---|
| [assign_overlapping_final](assign_overlapping_final.f90) | `2 1` | gfortran 13 to 16: `0 0`<br>nvfortran: `2 2` | [gcc-dev 187](https://github.com/krystophny/gcc-dev/issues/187) |
| [assign_overlapping_reversed](assign_overlapping_reversed.f90) | `2 1` | nvfortran: `2 2` |  |
| [argument_in_parentheses](argument_in_parentheses.f90) | `abc` | gfortran 13 to 16, nvfortran, LFortran: `zzz` | [gcc-dev 188](https://github.com/krystophny/gcc-dev/issues/188) |
| [argument_in_parentheses_elemental](argument_in_parentheses_elemental.f90) | `abc` | gfortran 13 to 16, nvfortran, LFortran: `zzz` | [gcc-dev 188](https://github.com/krystophny/gcc-dev/issues/188) |
| [assign_scalar_deferred_length](assign_scalar_deferred_length.f90) | `2` | gfortran 13 to 16, nvfortran, LFortran: `5` | [gcc-dev 189](https://github.com/krystophny/gcc-dev/issues/189) |
| [final_result_in_header](final_result_in_header.f90) | `3` | gfortran 13 to 16: `0` | [gcc-dev 190](https://github.com/krystophny/gcc-dev/issues/190) |
| [pointer_component_to_len](pointer_component_to_len.f90) | `4` | gfortran 13 to 16, nvfortran: `0`<br>ifx, LFortran: rejected | [gcc-dev 191](https://github.com/krystophny/gcc-dev/issues/191) |
| [is_contiguous_one_element](is_contiguous_one_element.f90) | `T` | gfortran 13 to 16, LFortran: `F` | [gcc-dev 192](https://github.com/krystophny/gcc-dev/issues/192) |
| [write_internal_array](write_internal_array.f90) | `1 2 3` | gfortran 13 to 16: runtime error: End of record | [gcc-dev 193](https://github.com/krystophny/gcc-dev/issues/193) |
| [protected_pointer_component](protected_pointer_component.f90) | `2` | gfortran 16, ifx, nvfortran, LFortran: rejected | [gcc-dev 194](https://github.com/krystophny/gcc-dev/issues/194) |
| [protected_pointer_element](protected_pointer_element.f90) | `2 1` | gfortran 13 to 16, LFortran: rejected | [gcc-dev 194](https://github.com/krystophny/gcc-dev/issues/194) |
| [external_with_implicit_result](external_with_implicit_result.f90) | `2.0` | gfortran 15, 16: rejected | [gcc-dev 195](https://github.com/krystophny/gcc-dev/issues/195) |
| [value_array](value_array.f90) | `1 1` | gfortran 13 to 16, nvfortran: rejected<br>LFortran: `5 5` | [gcc-dev 196](https://github.com/krystophny/gcc-dev/issues/196) |
| [value_array_and_text](value_array_and_text.f90) | `1 2 3 ab` | gfortran 13 to 16, nvfortran: rejected<br>LFortran: `1 2 3 zz` | [gcc-dev 196](https://github.com/krystophny/gcc-dev/issues/196) |
| [null_for_optional_procedure](null_for_optional_procedure.f90) | `F` | gfortran 13 to 16, nvfortran: rejected | [gcc-dev 197](https://github.com/krystophny/gcc-dev/issues/197) |
| [data_repeat_array_of_component](data_repeat_array_of_component.f90) | `10 10 10 10` | gfortran 13 to 16, nvfortran: rejected | [gcc-dev 198](https://github.com/krystophny/gcc-dev/issues/198) |
| [data_repeat_component](data_repeat_component.f90) | `10 10` | nvfortran: rejected | [gcc-dev 198](https://github.com/krystophny/gcc-dev/issues/198) |
| [data_complex_parts](data_complex_parts.f90) | `(1.0, 2.0)` | gfortran 13 to 16, ifx, nvfortran, LFortran: rejected | [gcc-dev 199](https://github.com/krystophny/gcc-dev/issues/199) |
| [constructor_with_target](constructor_with_target.f90) | `7` | gfortran 13 to 16, ifx, nvfortran, LFortran: rejected | [gcc-dev 200](https://github.com/krystophny/gcc-dev/issues/200) |
| [minloc_mask_kind](minloc_mask_kind.f90) | `2 3` | gfortran 13 to 16, nvfortran, LFortran: rejected | [gcc-dev 201](https://github.com/krystophny/gcc-dev/issues/201) |
| [minloc_forms](minloc_forms.f90) | `2 3 2 2` | gfortran 13 to 16, nvfortran: rejected | [gcc-dev 201](https://github.com/krystophny/gcc-dev/issues/201) |
| [implicit_type_of_scope](implicit_type_of_scope.f90) | `1.5` | gfortran 13 to 16, nvfortran, LFortran: rejected | [gcc-dev 202](https://github.com/krystophny/gcc-dev/issues/202) |
| [internal_file_pointer_function](internal_file_pointer_function.f90) | `42` | gfortran 13 to 16, nvfortran: rejected | [gcc-dev 203](https://github.com/krystophny/gcc-dev/issues/203) |
| [constructor_parameterized_parent](constructor_parameterized_parent.f90) | `1 2` | gfortran 13 to 16, nvfortran, LFortran: rejected | [gcc-dev 204](https://github.com/krystophny/gcc-dev/issues/204) |
| [lastprivate_orphaned](lastprivate_orphaned.f90) | `3` | gfortran 13 to 16, LFortran: rejected | [gcc-dev 205](https://github.com/krystophny/gcc-dev/issues/205) |
| [null_optional_allocatable](null_optional_allocatable.f90) | `T 1` | gfortran 13, 14: rejected<br>gfortran 15, 16: internal error | [gcc-dev 206](https://github.com/krystophny/gcc-dev/issues/206) |
| [constructor_unallocated_text](constructor_unallocated_text.f90) | `F` | gfortran 13 to 16: internal error | [gcc-dev 207](https://github.com/krystophny/gcc-dev/issues/207) |
| [constructor_text_function](constructor_text_function.f90) | `abcd` | gfortran 13 to 16: internal error | [gcc-dev 208](https://github.com/krystophny/gcc-dev/issues/208) |
| [deferred_text_pointer_rank_2](deferred_text_pointer_rank_2.f90) | `3 2 2` | gfortran 13 to 16: internal error | [gcc-dev 209](https://github.com/krystophny/gcc-dev/issues/209) |
| [substring_of_associate_name](substring_of_associate_name.f90) | `pass` | gfortran 13 to 16: internal error | [gcc-dev 210](https://github.com/krystophny/gcc-dev/issues/210) |
| [select_type_associate_name](select_type_associate_name.f90) | `abcd` | gfortran 13: rejected<br>gfortran 14 to 16: internal error | [gcc-dev 211](https://github.com/krystophny/gcc-dev/issues/211) |
| [null_mold_class_array](null_mold_class_array.f90) | `F` | gfortran 13 to 16: internal error | [gcc-dev 212](https://github.com/krystophny/gcc-dev/issues/212) |
| [pointer_component_automatic_result](pointer_component_automatic_result.f90) | `2 4 6` | gfortran 13 to 16: internal error | [gcc-dev 213](https://github.com/krystophny/gcc-dev/issues/213) |
| [pointer_component_class_result](pointer_component_class_result.f90) | `3` | gfortran 13 to 16: internal error | [gcc-dev 214](https://github.com/krystophny/gcc-dev/issues/214) |
| [pointer_bounds_text_component](pointer_bounds_text_component.f90) | `2 abc` | gfortran 13 to 16: internal error | [gcc-dev 215](https://github.com/krystophny/gcc-dev/issues/215) |
| [same_type_as_function](same_type_as_function.f90) | `T` | gfortran 13 to 16: internal error | [gcc-dev 216](https://github.com/krystophny/gcc-dev/issues/216) |
| [storage_size_section](storage_size_section.f90) | `32` | gfortran 13 to 16: internal error<br>LFortran: `8` | [gcc-dev 217](https://github.com/krystophny/gcc-dev/issues/217) |
| [storage_size_section_of_component](storage_size_section_of_component.f90) | `32 12` | gfortran 13 to 16, nvfortran: internal error<br>LFortran: `32 4` | [gcc-dev 217](https://github.com/krystophny/gcc-dev/issues/217) |
| [size_adjustl](size_adjustl.f90) | `2` | gfortran 13 to 16: internal error | [gcc-dev 218](https://github.com/krystophny/gcc-dev/issues/218) |
| [taskloop_reduction_array](taskloop_reduction_array.f90) | `16.0 16.0` | gfortran 13 to 16: internal error<br>flang, ifx, nvfortran: rejected<br>LFortran: `1.00000000 1.00000000` | [gcc-dev 219](https://github.com/krystophny/gcc-dev/issues/219) |
| [copyin_small_logical](copyin_small_logical.f90) | `T T` | LFortran: rejected |  |
| [final_private_copies](final_private_copies.f90) | `5` | gfortran 13 to 16, flang, ifx, nvfortran: `1` | [issue 32](https://github.com/lazy-fortran/fortsuite/issues/32) |
| [bounds_of_source_function](bounds_of_source_function.f90) | `1 1 1` | flang: `1 5 5`<br>nvfortran: `5 5 5`<br>LFortran: `1 5 1` | [issue 35](https://github.com/lazy-fortran/fortsuite/issues/35) |

## Programs that are invalid or whose answer the standards leave open

The issues have the results of all compilers and the clauses.

| Program | Question |
|---|---|
| [final_result_in_if](final_result_in_if.f90) | [Time at which a function result in the header of a construct is finalized](https://github.com/lazy-fortran/fortsuite/issues/29) |
| [final_two_results](final_two_results.f90) | [Order in which function results of one statement are finalized](https://github.com/lazy-fortran/fortsuite/issues/28) |
| [is_contiguous_empty](is_contiguous_empty.f90) | [IS_CONTIGUOUS of an array section without elements](https://github.com/lazy-fortran/fortsuite/issues/34) |
| [names_of_interface_body](names_of_interface_body.f90) | [Names declared in the interface body of a separate module procedure within MODULE PROCEDURE](https://github.com/lazy-fortran/fortsuite/issues/30) |
| [pointer_with_interface_sin](pointer_with_interface_sin.f90) | [Specific intrinsic function that is elemental as the interface of a procedure pointer](https://github.com/lazy-fortran/fortsuite/issues/31) |
| [default_none_procedure_pointer](default_none_procedure_pointer.f90) | [DEFAULT(NONE) and procedure pointers](https://github.com/lazy-fortran/fortsuite/issues/33) |
| [module_with_own_interface](module_with_own_interface.f90) | [External procedure that uses a module with an interface body of its own name](https://github.com/lazy-fortran/fortsuite/issues/36) |
| [complex_times_real_signs](complex_times_real_signs.f90) | [Signs of zero and NaN for operations between complex and real numbers](https://github.com/lazy-fortran/fortsuite/issues/37) |
| [complex_by_zero](complex_by_zero.f90) | [Signs of zero and NaN for operations between complex and real numbers](https://github.com/lazy-fortran/fortsuite/issues/37) |
| [loop_to_huge](loop_to_huge.f90) | [Loops whose last value is the largest integer](https://github.com/lazy-fortran/fortsuite/issues/38) |
| [implied_do_to_huge](implied_do_to_huge.f90) | [Loops whose last value is the largest integer](https://github.com/lazy-fortran/fortsuite/issues/38) |
| [namelist_form](namelist_form.f90) | [Form of namelist output for structures and arrays](https://github.com/lazy-fortran/fortsuite/issues/39) |
