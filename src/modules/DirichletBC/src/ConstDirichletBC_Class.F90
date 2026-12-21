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

MODULE ConstDirichletBC_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE
PRIVATE

PUBLIC :: ConstDirichletBCDeallocate
PUBLIC :: ConstDirichletBCDisplay
PUBLIC :: ConstDirichletBC_
PUBLIC :: ConstDirichletBCPointer_
PUBLIC :: GetConstDirichletBCPointer
PUBLIC :: ConstDirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                                           ConstDirichletBC_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-01
! summary: Constant Dirichlet boundary condition
!
! `ConstDirichletBC_` extends `DirichletBC_`. It adds no components of
! its own. It is for conditions with a constant value.
! These need less data from the user than a general condition.
!
! The finalizer of `DirichletBC_` deallocates the object when it goes out
! of scope. The type overrides `ImportFromToml1` with
! [[obj_ImportConstBCFromToml]].
!
! There are two types of lists for several conditions.
!
! - `DirichletBCPointer_` holds any Dirichlet condition. The fields take
!   this list, and `ConstDirichletBCImportFromToml` returns it. Use it
!   with `DirichletBCDeallocate`, `DirichletBCDisplay` and
!   `GetDirichletBCPointer`.
! - `ConstDirichletBCPointer_` holds only constant conditions. Use it for
!   a list that you build yourself, with `ConstDirichletBCDeallocate`,
!   `ConstDirichletBCDisplay` and `GetConstDirichletBCPointer`.
!
! Changes:
!   - 2026-12-21: The finalizer `obj_Final` is removed. The one of
!     `DirichletBC_` does the same work.
!
! See also: [[DirichletBC_]], [[ConstDirichletBCPointer_]]

TYPE, EXTENDS(DirichletBC_) :: ConstDirichletBC_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => &
    obj_ImportConstBCFromToml
  !! Initiate from a toml table (overriding)
END TYPE ConstDirichletBC_

!----------------------------------------------------------------------------
!                                                    ConstDirichletBCPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper of `ConstDirichletBC_`
!
! This type lets you build an array of pointers to `ConstDirichletBC_`.
! Fortran does not allow an array of pointers directly.
!
! @note
! `ConstDirichletBCImportFromToml` does not use this type. It returns a
! list of `DirichletBCPointer_`.
! @endnote
!
! See also: [[ConstDirichletBC_]]

TYPE :: ConstDirichletBCPointer_
  CLASS(ConstDirichletBC_), POINTER :: ptr => NULL()
  !! Pointer to a constant Dirichlet condition, null by default
END TYPE ConstDirichletBCPointer_

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocate an array of `ConstDirichletBC_`
!
! This routine does nothing if `obj` is not allocated.
! Otherwise it deallocates the data of each element and then `obj`.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ConstDirichletBCDeallocate_test_1.F90)
!
! See also: [[obj_Deallocate_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    TYPE(ConstDirichletBC_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Array of boundary conditions to deallocate
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE

INTERFACE ConstDirichletBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Vector
END INTERFACE ConstDirichletBCDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocate an array of `ConstDirichletBCPointer_`
!
! This routine does nothing if `obj` is not allocated.
! Otherwise it deallocates the target of each associated `obj(ii)%ptr`.
! Then it deallocates `obj`.
!
! @note
! The list owns its targets. Each target must come from `ALLOCATE`.
! Never point an element to a local variable, and never put one target in
! two lists, if you free the list with this routine.
! @endnote
!
! @note
! For the list of `ConstDirichletBCImportFromToml`, use
! `DirichletBCDeallocate`.
! @endnote
!
! Changes:
!   - 2026-12-21: The targets are freed. Before, they leaked.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ConstDirichletBCDeallocate_test_1.F90)
!
! See also: [[obj_Deallocate_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(ConstDirichletBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Array of pointers to deallocate
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE

INTERFACE ConstDirichletBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Ptr_Vector
END INTERFACE ConstDirichletBCDeallocate

!----------------------------------------------------------------------------
!                                             GetConstDirichletBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-27
! summary: Get a pointer to a `ConstDirichletBC_` from an array of pointers
!
! This function returns the pointer `bc(bcNo)%ptr`.
! If `bcNo` is absent, it uses `SIZE(bc)`.
!
! @note
! Debug builds check that `bcNo` is between 1 and `SIZE(bc)` and that the
! pointer is associated.
! @endnote
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/GetConstDirichletBCPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetConstDirichletBCPointer(bc, bcNo) RESULT(ans)
    CLASS(ConstDirichletBCPointer_), INTENT(IN) :: bc(:)
    !! Array of pointers to constant Dirichlet conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: bcNo
    !! Index of the boundary condition in `bc`, default is `SIZE(bc)`
    CLASS(ConstDirichletBC_), POINTER :: ans
    !! Pointer to the selected boundary condition
  END FUNCTION obj_GetConstDirichletBCPointer
END INTERFACE

INTERFACE GetConstDirichletBCPointer
  MODULE PROCEDURE obj_GetConstDirichletBCPointer
END INTERFACE GetConstDirichletBCPointer

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-06
! summary: Import a `ConstDirichletBC_` from a toml table
!
! This routine overrides `ImportFromToml1` of the parent class.
! It reads a constant boundary condition from `table`.
! A constant condition needs less data from the user than a general one.
! The keys are `name`, `idof`, `isNormal`, `isTangent`, `value` and
! `boundary`.
!
! See also: [[AbstractBC_:ImportConstBCFromToml]]

INTERFACE
  MODULE SUBROUTINE obj_ImportConstBCFromToml(obj, table, dom)
    CLASS(ConstDirichletBC_), INTENT(INOUT) :: obj
    !! Boundary condition to initiate
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table that holds the data of the condition
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain of the boundary condition
  END SUBROUTINE obj_ImportConstBCFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Read an array of constant Dirichlet conditions from a toml table
!
! This routine reads the array of tables called `tomlName` from `table`.
! It creates one `ConstDirichletBC_` for each entry.
!
! 1. If `tomlName` is not in `table`, there is nothing to import. Then
!    `obj` gets the size 0 if it is not allocated. If it is allocated, it
!    stays as it is.
! 2. If `obj` is not allocated, it allocates one element for each entry.
! 3. For each entry, it allocates `obj(ii)%ptr` when `ptr` has no target.
! 4. It then imports the entry into `obj(ii)%ptr`, with the domain `dom`.
!
! An entry needs only the keys of a constant condition. See
! [[obj_ImportConstBCFromToml]].
!
! The list type is `DirichletBCPointer_`, because the fields take this
! type. So use `DirichletBCDeallocate`, `DirichletBCDisplay` and
! `GetDirichletBCPointer` with the result.
!
! @note
! If `obj` is already allocated, its size must equal the number of
! entries. An associated `obj(ii)%ptr` must point to an object of type
! `ConstDirichletBC_`. Only debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ConstDirichletBCImportFromToml_test_1.F90)
! - [test 2](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom, tomlName)
    TYPE(DirichletBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Boundary conditions read from the table
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table that holds the array `tomlName`
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain of the boundary conditions
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the array of tables in `table`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

INTERFACE ConstDirichletBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml1
END INTERFACE ConstDirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Read an array of constant Dirichlet conditions from a toml file
!
! This routine reads a toml file and imports the array of tables called
! `tomlName`. Give the file as an open `afile` or as a `filename`.
! The import rules are those of [[obj_ImportFromToml1]].
!
! If `printToml` is true, it first prints the array `tomlName`.
!
! Changes:
!   - 2026-12-21: `printToml` works.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ConstDirichletBCImportFromToml_test_1.F90)
! - [test 2](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, dom, tomlName, afile, filename, printToml)
    TYPE(DirichletBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Boundary conditions read from the file
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain of the boundary conditions
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the array of tables in the toml file
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Toml file, as an open text file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the toml file, used when `afile` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the array `tomlName`, default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE ConstDirichletBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE ConstDirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Display an array of `ConstDirichletBC_`
!
! This routine displays each element `ii` of `obj` with the message
! `msg(ii): `.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ConstDirichletBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(ConstDirichletBC_), INTENT(IN) :: obj(:)
    !! Array of boundary conditions to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Message used as the prefix of each element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! Unit number to write to, default is the standard output
  END SUBROUTINE obj_Display_Vector
END INTERFACE

INTERFACE ConstDirichletBCDisplay
  MODULE PROCEDURE obj_Display_Vector
END INTERFACE ConstDirichletBCDisplay

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Display an array of `ConstDirichletBCPointer_`
!
! This routine prints `msg`. Then it handles each element `ii` of `obj`.
!
! 1. It prints whether `obj(ii)%ptr` is associated.
! 2. If it is associated, it displays the boundary condition with the
!    message `msg(ii): `.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ConstDirichletBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(ConstDirichletBCPointer_), INTENT(IN) :: obj(:)
    !! Array of pointers to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! Unit number to write to, default is the standard output
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE

INTERFACE ConstDirichletBCDisplay
  MODULE PROCEDURE obj_Display_Ptr_Vector
END INTERFACE ConstDirichletBCDisplay

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ConstDirichletBC_Class
