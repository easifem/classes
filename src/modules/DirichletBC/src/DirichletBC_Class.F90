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

MODULE DirichletBC_Class
USE AbstractBC_Class, ONLY: AbstractBC_
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE
PRIVATE

PUBLIC :: DirichletBCDeallocate
PUBLIC :: DirichletBCDisplay
PUBLIC :: DirichletBC_
PUBLIC :: DirichletBCPointer_
PUBLIC :: GetDirichletBCPointer
PUBLIC :: DirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                                               DirichletBC_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-01
! summary: Dirichlet boundary condition class
!
! `DirichletBC_` extends `AbstractBC_`. It adds no components of its own.
! All data and methods come from `AbstractBC_`.
!
! The finalizer `obj_Final` deallocates the object when it goes out of
! scope.
!
! Use `DirichletBCPointer_` to hold several boundary conditions in one
! array.
!
! See also: [[AbstractBC_]], [[DirichletBCPointer_]]

TYPE, EXTENDS(AbstractBC_) :: DirichletBC_
CONTAINS
  FINAL :: obj_Final
  !! Finalizer, deallocates the object
END TYPE DirichletBC_

!----------------------------------------------------------------------------
!                                                         DirichletBCPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper of `DirichletBC_`
!
! This type lets you build an array of pointers to `DirichletBC_`.
! Fortran does not allow an array of pointers directly.
!
! See also: [[DirichletBC_]]

TYPE :: DirichletBCPointer_
  CLASS(DirichletBC_), POINTER :: ptr => NULL()
  !! Pointer to a Dirichlet boundary condition, null by default
END TYPE DirichletBCPointer_

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocate an array of `DirichletBC_`
!
! This routine deallocates the content of each element of `obj`.
! Then it deallocates `obj` itself.
! If `obj` is not allocated, it does nothing.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/DirichletBCDeallocate_test_1.F90)

INTERFACE DirichletBCDeallocate
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    TYPE(DirichletBC_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Array of boundary conditions, deallocated on return
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE DirichletBCDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocate an array of `DirichletBCPointer_`
!
! This routine deallocates the target of each associated element of
! `obj`. Then it deallocates `obj`.
! If `obj` is not allocated, it does nothing.
! The targets may be of any child type of `DirichletBC_`. So use this
! routine also for the lists of `ConstDirichletBCImportFromToml` and
! `ZeroDirichletBCImportFromToml`.
!
! @note
! The list owns its targets. Each target must come from `ALLOCATE`, for
! example from `DirichletBCImportFromToml`. Never point an element to a
! local variable, and never put one target in two lists, if you free the
! list with this routine.
! @endnote
!
! Changes:
!   - 2026-12-21: The targets are freed. Before, they leaked.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/DirichletBCDeallocate_test_1.F90)

INTERFACE DirichletBCDeallocate
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(DirichletBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Array of pointers, deallocated on return
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE DirichletBCDeallocate

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `DirichletBC_`
!
! The compiler calls this routine when a `DirichletBC_` object goes out
! of scope. It deallocates the content of `obj`.

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(DirichletBC_), INTENT(INOUT) :: obj
    !! Boundary condition to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetDirichletBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-27
! summary: Get a pointer to a `DirichletBC_` from an array of pointers
!
! This function returns the pointer stored in `bc(bcNo)%ptr`.
! If `bcNo` is absent, it uses the last element of `bc`.
!
! @note
! `bcNo` must be between 1 and `SIZE(bc)`. `bc(bcNo)%ptr` must point to
! a target. Only debug builds check these conditions.
! @endnote
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/GetDirichletBCPointer_test_1.F90)

INTERFACE GetDirichletBCPointer
  MODULE FUNCTION obj_GetDirichletBCPointer(bc, bcNo) RESULT(ans)
    CLASS(DirichletBCPointer_), INTENT(IN) :: bc(:)
    !! Array of pointers to Dirichlet boundary conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: bcNo
    !! Index of the boundary condition in `bc`, default `SIZE(bc)`
    CLASS(DirichletBC_), POINTER :: ans
    !! Pointer to the selected boundary condition
  END FUNCTION obj_GetDirichletBCPointer
END INTERFACE GetDirichletBCPointer

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Read an array of Dirichlet boundary conditions from a toml table
!
! This routine reads the array of tables called `tomlName` from `table`.
! It creates one boundary condition for each entry.
!
! 1. If `tomlName` is not in `table`, there is nothing to import. Then
!    `obj` gets the size 0 if it is not allocated. If it is allocated, it
!    stays as it is.
! 2. If `obj` is not allocated, it allocates one element for each entry.
! 3. For each entry, it allocates `obj(ii)%ptr` when `ptr` has no target.
! 4. It then imports the entry into `obj(ii)%ptr`, with the domain `dom`.
!
! @note
! If `obj` is already allocated, its size must equal the number of
! entries. An associated `obj(ii)%ptr` must point to an object of type
! `DirichletBC_`. Only debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_1.F90)
! - [test 2](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE DirichletBCImportFromToml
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
END INTERFACE DirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Read an array of Dirichlet boundary conditions from a toml file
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
! - [test 1](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_1.F90)
! - [test 2](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE DirichletBCImportFromToml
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
END INTERFACE DirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Display an array of `DirichletBC_`
!
! This routine displays each element of `obj` in turn.
! The message of element `ii` is `msg` followed by `(ii): `.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/DirichletBCDisplay_test_1.F90)

INTERFACE DirichletBCDisplay
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(DirichletBC_), INTENT(IN) :: obj(:)
    !! Boundary conditions to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before each element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! Unit number to write to, default is the standard output
  END SUBROUTINE obj_Display_Vector
END INTERFACE DirichletBCDisplay

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Display an array of `DirichletBCPointer_`
!
! This routine first prints `msg`. Then, for each element `ii`, it
! prints whether `obj(ii)%ptr` is associated. If it is, the routine
! also displays the target.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/DirichletBCDisplay_test_1.F90)

INTERFACE DirichletBCDisplay
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: obj(:)
    !! Array of pointers to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the output
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! Unit number to write to, default is the standard output
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE DirichletBCDisplay

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DirichletBC_Class
