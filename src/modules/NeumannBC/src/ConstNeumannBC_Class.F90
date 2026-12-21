! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

MODULE ConstNeumannBC_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE NeumannBC_Class, ONLY: NeumannBC_
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE

PUBLIC :: ConstNeumannBC_
PUBLIC :: ConstNeumannBCPointer_
PUBLIC :: ConstNeumannBCDeallocate
PUBLIC :: ConstNeumannBCDisplay
PUBLIC :: GetConstNeumannBCPointer
PUBLIC :: ConstNeumannBCImportFromToml

!----------------------------------------------------------------------------
!                                                               ConstNeumannBC_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-01
! summary: Neumann boundary condition with a constant value
!
! `ConstNeumannBC_` extends `NeumannBC_`.
! It holds a Neumann condition whose value is constant.
! Its toml input needs less data than the one of `NeumannBC_`.
! The type adds no components.
! It overrides `ImportFromToml1` and has a finalizer.
!
! There are two types of lists for several conditions.
!
! - `NeumannBCPointer_` holds any Neumann condition. The fields take this
!   list, and `ConstNeumannBCImportFromToml` returns it. Use it with
!   `NeumannBCDeallocate`, `NeumannBCDisplay` and `GetNeumannBCPointer`.
! - `ConstNeumannBCPointer_` holds only constant conditions. Use it for a
!   list that you build yourself, with `ConstNeumannBCDeallocate`,
!   `ConstNeumannBCDisplay` and `GetConstNeumannBCPointer`.

TYPE, EXTENDS(NeumannBC_) :: ConstNeumannBC_
CONTAINS
  FINAL  :: obj_Final
  !! Finalizer, calls `Deallocate`
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => &
    obj_ImportConstBCFromToml
  !! Initiate ConstNeumannBC from toml table (overriding)
END TYPE ConstNeumannBC_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a `ConstNeumannBC_`
!
! This type wraps a pointer, so that you can build arrays of pointers.
!
! @note
! `ConstNeumannBCImportFromToml` does not use this type. It returns a
! list of `NeumannBCPointer_`.
! @endnote

TYPE :: ConstNeumannBCPointer_
  CLASS(ConstNeumannBC_), POINTER :: ptr => NULL()
  !! Pointer to the condition, null by default
END TYPE ConstNeumannBCPointer_

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates an array of `ConstNeumannBC_`
!
! This routine is part of the generic `ConstNeumannBCDeallocate`.
! It calls `Deallocate` on each item of `obj`.
! Then it deallocates `obj`.
! If `obj` is not allocated, nothing happens.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/ConstNeumannBCDeallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    TYPE(ConstNeumannBC_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Array of conditions to deallocate
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE

INTERFACE ConstNeumannBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Vector
END INTERFACE ConstNeumannBCDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates an array of `ConstNeumannBCPointer_`
!
! This routine is part of the generic `ConstNeumannBCDeallocate`.
! It deallocates the target of each associated pointer.
! Then it deallocates `obj`.
! If `obj` is not allocated, nothing happens.
!
! @note
! The list owns its targets. Each target must come from `ALLOCATE`.
! Never point an element to a local variable, and never put one target in
! two lists, if you free the list with this routine.
! @endnote
!
! @note
! For the list of `ConstNeumannBCImportFromToml`, use
! `NeumannBCDeallocate`.
! @endnote
!
! Changes:
!   - 2026-12-21: The targets are freed. Before, they leaked.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/ConstNeumannBCDeallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(ConstNeumannBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Array of pointers to deallocate
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE

INTERFACE ConstNeumannBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Ptr_Vector
END INTERFACE ConstNeumannBCDeallocate

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `ConstNeumannBC_`
!
! The compiler calls this routine when an object of type
! `ConstNeumannBC_` is destroyed.
! It calls `Deallocate` on `obj`.

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(ConstNeumannBC_), INTENT(INOUT) :: obj
    !! Condition to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetConstNeumannBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-27
! summary: Returns a pointer to one constant Neumann condition
!
! This function returns the pointer stored in `bc(bcNo)%ptr`.
! If `bcNo` is absent, it uses the last item of `bc`.
!
! @note
! `bcNo` must be between 1 and `SIZE(bc)`, and the pointer must be
! associated. Only debug builds check this.
! @endnote
!
! Changes:
!   - 2023-09-10
!
! Returns:
!   ans : `CLASS(ConstNeumannBC_), POINTER` - the selected condition
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/GetConstNeumannBCPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetConstNeumannBCPointer(bc, bcNo) RESULT(ans)
    CLASS(ConstNeumannBCPointer_), INTENT(IN) :: bc(:)
    !! Array of pointers to the conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: bcNo
    !! Index of the condition in `bc`, default is `SIZE(bc)`
    CLASS(ConstNeumannBC_), POINTER :: ans
    !! Pointer to the selected condition
  END FUNCTION obj_GetConstNeumannBCPointer
END INTERFACE

INTERFACE GetConstNeumannBCPointer
  MODULE PROCEDURE obj_GetConstNeumannBCPointer
END INTERFACE GetConstNeumannBCPointer

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-06
! summary: Reads one constant Neumann condition from a toml table
!
! This routine is the `ImportFromToml1` binding of `ConstNeumannBC_`.
! It reads the data of one condition from `table` into `obj`.
! It needs only the constant data of the condition.
! The nodal value type is set to constant.
!
! It does not call `SetElemToLocalBoundary`.
! The array readers do that after this call.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/ConstNeumannBCImportFromToml_test_1.F90)
!
! See also: [[AbstractBC_:ImportConstBCFromToml]],
! [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportConstBCFromToml(obj, table, dom)
    CLASS(ConstNeumannBC_), INTENT(INOUT) :: obj
    !! Condition to fill
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table of one condition
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain on which the condition acts
  END SUBROUTINE obj_ImportConstBCFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads an array of constant Neumann conditions from a toml table
!
! This routine reads the array named `tomlName` from `table`.
! Each entry of the array becomes one `ConstNeumannBC_`.
!
! 1. If the array is missing, there is nothing to import. Then `obj`
!    gets the size 0 if it is not allocated. If it is allocated, it stays
!    as it is.
! 2. If `obj` is not allocated, it is allocated with one item for each
!    entry of the array.
! 3. Each entry is read with the type-bound `ImportFromToml`.
! 4. The element-to-boundary map of each condition is set with
!    `SetElemToLocalBoundary`.
!
! The list type is `NeumannBCPointer_`, because the fields take this
! type. So use `NeumannBCDeallocate`, `NeumannBCDisplay` and
! `GetNeumannBCPointer` with the result.
!
! @note
! If `obj` is already allocated, its size must equal the number of
! entries in the array. An associated `obj(ii)%ptr` must point to an
! object of type `ConstNeumannBC_`. Only debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/ConstNeumannBCImportFromToml_test_1.F90)
! - [test 2](|classes|NeumannBC/examples/NeumannBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml2]], [[obj_ImportConstBCFromToml]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom, tomlName)
    TYPE(NeumannBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Pointers to the imported conditions.
    !! The target of each pointer is a `ConstNeumannBC_`.
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table that holds the array
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain on which the conditions act
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the toml array that holds the conditions
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

INTERFACE ConstNeumannBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml1
END INTERFACE ConstNeumannBCImportFromToml

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads an array of constant Neumann conditions from a toml file
!
! This routine opens the toml file and reads the array named `tomlName`.
! It creates one `ConstNeumannBC_` for each entry of the array.
! The conditions are returned in `obj`.
!
! The file is given by `afile` or by `filename`.
!
! The rules for `obj` are the same as in [[obj_ImportFromToml1]].
! If `printToml` is true, it first prints the array `tomlName`.
!
! Changes:
!   - 2026-12-21: `printToml` works.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/ConstNeumannBCImportFromToml_test_1.F90)
! - [test 2](|classes|NeumannBC/examples/NeumannBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, dom, tomlName, afile, filename, printToml)
    TYPE(NeumannBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Pointers to the imported conditions.
    !! The target of each pointer is a `ConstNeumannBC_`.
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain on which the conditions act
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the toml array that holds the conditions
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Toml file to read from
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the toml file to read from
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the array `tomlName`, default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE ConstNeumannBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE ConstNeumannBCImportFromToml

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Display an array of `ConstNeumannBC_` objects
!
! Displays each element of `obj` in order.
! The message of element `ii` is `msg` followed by `(ii): `.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/ConstNeumannBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(ConstNeumannBC_), INTENT(IN) :: obj(:)
    !! array of boundary conditions to display
    CHARACTER(*), INTENT(IN) :: msg
    !! prefix of the message printed before each element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display_Vector
END INTERFACE

INTERFACE ConstNeumannBCDisplay
  MODULE PROCEDURE obj_Display_Vector
END INTERFACE ConstNeumannBCDisplay

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Display an array of `ConstNeumannBCPointer_` objects
!
! Prints `msg`, then goes through `obj` in order.
! For each element, it prints whether the pointer is associated.
! If the pointer is associated, it also displays the object it points to.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/ConstNeumannBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(ConstNeumannBCPointer_), INTENT(IN) :: obj(:)
    !! array of pointers to boundary conditions
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first, also the prefix of each element message
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE

INTERFACE ConstNeumannBCDisplay
  MODULE PROCEDURE obj_Display_Ptr_Vector
END INTERFACE ConstNeumannBCDisplay

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ConstNeumannBC_Class
