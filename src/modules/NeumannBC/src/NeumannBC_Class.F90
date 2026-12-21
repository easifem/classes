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

MODULE NeumannBC_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE

PUBLIC :: NeumannBC_
PUBLIC :: NeumannBCPointer_
PUBLIC :: NeumannBCDeallocate
PUBLIC :: NeumannBCDisplay
PUBLIC :: GetNeumannBCPointer
PUBLIC :: NeumannBCImportFromToml

!----------------------------------------------------------------------------
!                                                               NeumannBC_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-01
! summary: Neumann boundary condition
!
! `NeumannBC_` extends `DirichletBC_`. It adds no components and no
! bindings of its own, so it uses the data and methods of `DirichletBC_`.
!
! The type has a finalizer, `obj_Final`. It deallocates the object when
! the object goes out of scope.
!
! Use the generic procedures `NeumannBCDeallocate`, `NeumannBCDisplay`,
! `GetNeumannBCPointer` and `NeumannBCImportFromToml` to work with
! vectors of `NeumannBC_` and `NeumannBCPointer_`.
!
! See also: [[DirichletBC_]], [[NeumannBCPointer_]]

TYPE, EXTENDS(DirichletBC_) :: NeumannBC_
CONTAINS
  FINAL :: obj_Final
  !! Finalizer, calls `DEALLOCATE`
END TYPE NeumannBC_

!----------------------------------------------------------------------------
!                                                           NeumannBCPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a `NeumannBC_` object
!
! Fortran cannot make an array of pointers directly. This type wraps
! one pointer, so that `TYPE(NeumannBCPointer_) :: bc(:)` works as an
! array of pointers to Neumann boundary conditions.
!
! See also: [[NeumannBC_]]

TYPE :: NeumannBCPointer_
  CLASS(NeumannBC_), POINTER :: ptr => NULL()
  !! Pointer to the Neumann boundary condition, null by default
END TYPE NeumannBCPointer_

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocate a vector of `NeumannBC_`
!
! This routine deallocates each element of `obj`, then `obj` itself.
! It does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/NeumannBCDeallocate_test_1.F90)
!
! See also: [[obj_Deallocate_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    TYPE(NeumannBC_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector to deallocate
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE

INTERFACE NeumannBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Vector
END INTERFACE NeumannBCDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocate a vector of `NeumannBCPointer_`
!
! This routine deallocates the target of each associated element of
! `obj`. Then it deallocates `obj`. It does nothing if `obj` is not
! allocated.
! The targets may be of any child type of `NeumannBC_`. So use this
! routine also for the lists of `ConstNeumannBCImportFromToml`.
!
! @note
! The list owns its targets. Each target must come from `ALLOCATE`, for
! example from `NeumannBCImportFromToml`. Never point an element to a
! local variable, and never put one target in two lists, if you free the
! list with this routine.
! @endnote
!
! Changes:
!   - 2026-12-21: The targets are freed. Before, they leaked.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/NeumannBCDeallocate_test_1.F90)
!
! See also: [[obj_Deallocate_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(NeumannBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers to deallocate
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE

INTERFACE NeumannBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Ptr_Vector
END INTERFACE NeumannBCDeallocate

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `NeumannBC_`
!
! The compiler calls this routine when a `NeumannBC_` object is
! destroyed. It deallocates the data held by `obj`.
!
! See also: [[NeumannBC_]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(NeumannBC_), INTENT(INOUT) :: obj
    !! object to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetNeumannBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-27
! summary: Get a pointer to one Neumann boundary condition in a vector
!
! This function returns the pointer stored in `bc(bcNo)%ptr`.
! If `bcNo` is absent, it returns the pointer of the last element.
!
! In debug mode, it raises an error when `bcNo` is not between 1 and
! `SIZE(bc)`, or when the pointer is not associated.
!
! Changes:
!   - 2023-09-10
!
! Returns:
!   ans : `CLASS(NeumannBC_), POINTER` - the selected boundary condition
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/GetNeumannBCPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetNeumannBCPointer(bc, bcNo) RESULT(ans)
    CLASS(NeumannBCPointer_), INTENT(IN) :: bc(:)
    !! vector of pointers to Neumann boundary conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: bcNo
    !! index of the boundary condition in `bc`, default `SIZE(bc)`
    CLASS(NeumannBC_), POINTER :: ans
    !! pointer to the selected boundary condition
  END FUNCTION obj_GetNeumannBCPointer
END INTERFACE

INTERFACE GetNeumannBCPointer
  MODULE PROCEDURE obj_GetNeumannBCPointer
END INTERFACE GetNeumannBCPointer

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Read Neumann boundary conditions from a TOML table
!
! This routine reads the TOML array named `tomlName` from `table`.
! Each entry of the array describes one boundary condition.
!
! 1. If the array is missing, there is nothing to import. Then `obj`
!    gets the size 0 if it is not allocated. If it is allocated, it stays
!    as it is.
! 2. If `obj` is not allocated, it is allocated with one element per
!    entry.
! 3. For each entry, a `NeumannBC_` object is allocated when
!    `obj(ii)%ptr` is not associated.
! 4. The object imports its data from the entry, using `dom`.
! 5. The object then calls `SetElemToLocalBoundary`.
!
! @note
! If `obj` is already allocated, its size must equal the number of
! entries in the array. An associated `obj(ii)%ptr` must point to an
! object of type `NeumannBC_`. Only debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/NeumannBCImportFromToml_test_1.F90)
! - [test 2](|classes|NeumannBC/examples/NeumannBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom, tomlName)
    TYPE(NeumannBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of boundary conditions, allocated here if needed
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds the array `tomlName`
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain on which the boundary conditions are defined
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the TOML array to read
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

INTERFACE NeumannBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml1
END INTERFACE NeumannBCImportFromToml

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Read Neumann boundary conditions from a TOML file
!
! This routine reads a TOML table from `afile` or from `filename`.
! Then it reads the array `tomlName` from that table, in the same way
! as [[obj_ImportFromToml1]].
!
! @note
! Pass either `afile` or `filename`.
! @endnote
!
! If `printToml` is true, it first prints the array `tomlName`.
!
! Changes:
!   - 2026-12-21: `printToml` works.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/NeumannBCImportFromToml_test_1.F90)
! - [test 2](|classes|NeumannBC/examples/NeumannBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, dom, tomlName, afile, filename, printToml)
    TYPE(NeumannBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of boundary conditions, allocated here if needed
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain on which the boundary conditions are defined
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the TOML array to read
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! TOML file that is already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the TOML file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the array `tomlName`, default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE NeumannBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE NeumannBCImportFromToml

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Display a vector of `NeumannBC_`
!
! This routine displays each element of `obj`. The message of element
! `ii` is `msg` followed by `(ii): `.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/NeumannBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(NeumannBC_), INTENT(IN) :: obj(:)
    !! vector to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before each element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display_Vector
END INTERFACE

INTERFACE NeumannBCDisplay
  MODULE PROCEDURE obj_Display_Vector
END INTERFACE NeumannBCDisplay

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Display a vector of `NeumannBCPointer_`
!
! This routine first prints `msg`. For each element `ii` of `obj`, it
! prints whether `obj(ii)%ptr` is associated. If it is, the routine
! displays the object that `ptr` points to.
!
! Examples
!
! - [test 1](|classes|NeumannBC/examples/NeumannBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(NeumannBCPointer_), INTENT(IN) :: obj(:)
    !! vector of pointers to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before each element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE

INTERFACE NeumannBCDisplay
  MODULE PROCEDURE obj_Display_Ptr_Vector
END INTERFACE NeumannBCDisplay

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE NeumannBC_Class
