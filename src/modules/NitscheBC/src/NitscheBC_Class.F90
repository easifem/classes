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

MODULE NitscheBC_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE NeumannBC_Class, ONLY: NeumannBC_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE

PUBLIC :: NitscheBCDeallocate
PUBLIC :: NitscheBCDisplay
PUBLIC :: NitscheBCPointer_
PUBLIC :: NitscheBC_
PUBLIC :: GetNitscheBCPointer
PUBLIC :: NitscheBCImportFromToml

!----------------------------------------------------------------------------
!                                                               NitscheBC_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-01
! summary: Nitsche boundary condition on the facets of a domain
!
! `NitscheBC_` extends `NeumannBC_`. It adds cell data for each
! boundary facet: the cell next to the facet, and the local number of
! the facet in that cell. The Nitsche method needs this cell data.
!
! The three components are filled by `SetCellData`. The facets are
! sorted by the entity number of their cell. The entity number is the
! mesh ID of the cell in the cell mesh. For cell entity `i`, the
! facets are stored from `cellEntity(i)` to `cellEntity(i+1) - 1` in
! `cellElem` and `localFacetID`.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
!
! See also: [[NitscheBCPointer_]]

TYPE, EXTENDS(NeumannBC_) :: NitscheBC_
  INTEGER(I4B), ALLOCATABLE :: cellElem(:)
  !! global cell number of each boundary facet
  INTEGER(I4B), ALLOCATABLE :: localFacetID(:)
  !! local number of each boundary facet in its cell
  INTEGER(I4B), ALLOCATABLE :: cellEntity(:)
  !! start index of each cell entity in `cellElem` and `localFacetID`
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocates the data of the object
  PROCEDURE, PUBLIC, PASS(obj) :: SetCellData => obj_SetCellData
  !! Sets the cell data of the boundary facets
  PROCEDURE, PUBLIC, PASS(obj) :: GetMinCellEntity => obj_GetMinCellEntity
  !! Returns the smallest cell entity number with facets
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxCellEntity => obj_GetMaxCellEntity
  !! Returns the largest cell entity number with facets
  PROCEDURE, PUBLIC, PASS(obj) :: IsCellEntityPresent => &
    obj_IsCellEntityPresent
  !! Checks if a cell entity has at least one facet
  PROCEDURE, PUBLIC, PASS(obj) :: GetStartIndex => obj_GetStartIndex
  !! Returns the first index of a cell entity
  PROCEDURE, PUBLIC, PASS(obj) :: GetEndIndex => obj_GetEndIndex
  !! Returns the last index of a cell entity
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellElem => obj_GetCellElem
  !! Returns the cell number of a boundary facet
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalFacetID => obj_GetLocalFacetID
  !! Returns the local facet number of a boundary facet
  FINAL :: obj_Final
  !! Finalizer, calls `DEALLOCATE`
END TYPE NitscheBC_

!----------------------------------------------------------------------------
!                                                         NitscheBCPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holds a pointer to a `NitscheBC_` object
!
! Use an array of this type to keep several Nitsche conditions.
! Each entry points to one condition.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/GetNitscheBCPointer_test_1.F90)
!
! See also: [[NitscheBC_]], [[obj_GetNitscheBCPointer]]

TYPE :: NitscheBCPointer_
  CLASS(NitscheBC_), POINTER :: ptr => NULL()
  !! pointer to the boundary condition
END TYPE NitscheBCPointer_

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocates the data of a `NitscheBC_` object
!
! This routine releases the data of the parent boundary condition.
! It then deallocates `cellElem`, `localFacetID` and `cellEntity`, if
! they are allocated.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/Deallocate_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/NitscheBCDeallocate_test_1.F90),
!   with the generic name `NitscheBCDeallocate`

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(NitscheBC_), INTENT(INOUT) :: obj
    !! the boundary condition to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE NitscheBCDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE NitscheBCDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates an allocatable vector of `NitscheBC_`
!
! This routine is part of the generic interface `NitscheBCDeallocate`.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/NitscheBCDeallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    TYPE(NitscheBC_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the vector of boundary conditions to deallocate
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE

INTERFACE NitscheBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Vector
END INTERFACE NitscheBCDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates an allocatable vector of `NitscheBCPointer_`
!
! This routine is part of the generic interface `NitscheBCDeallocate`.
! It deallocates the target of each associated pointer. Then it
! deallocates `obj`. It does nothing if `obj` is not allocated.
!
! @note
! The list owns its targets. Each target must come from `ALLOCATE`, for
! example from `NitscheBCImportFromToml`. Never point an element to a
! local variable, and never put one target in two lists, if you free the
! list with this routine.
! @endnote
!
! Changes:
!   - 2026-12-21: The targets are freed. Before, they leaked.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/NitscheBCDeallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(NitscheBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the vector of pointers to deallocate
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE

INTERFACE NitscheBCDeallocate
  MODULE PROCEDURE obj_Deallocate_Ptr_Vector
END INTERFACE NitscheBCDeallocate

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `NitscheBC_`
!
! The compiler calls this routine when a `NitscheBC_` object is
! destroyed. It calls `DEALLOCATE` on the object.
!
! See also: [[NitscheBC_:obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(NitscheBC_), INTENT(INOUT) :: obj
    !! the boundary condition to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetCellData@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the cell data of the boundary facets
!
! This routine finds the cell next to each facet of the boundary of the
! condition. It fills `cellElem` with the global cell numbers and
! `localFacetID` with the local facet numbers inside those cells. It also
! builds `cellEntity`.
!
! The data come from the list of the boundary faces of the condition. So
! the routine first calls [[AbstractBC_:SetElemToLocalBoundary]], which
! does nothing if this list is ready, for example after
! `NitscheBCImportFromToml`.
!
! The routine groups the facets by the entity number of their cell. The
! entity number is the mesh ID of the cell. Inside a group the facets
! keep the order of [[AbstractBC_:GetElemToFace]].
! `cellEntity(i)` is then the start index of cell entity `i` in
! `cellElem` and `localFacetID`. The last item of `cellEntity` is one past
! the end of the last entity.
!
! If the boundary has no facets, then there is no cell data:
! `GetMinCellEntity` and `GetMaxCellEntity` give 0.
!
! You can call the routine again: it replaces the old cell data.
!
! @note
! The boundary must be selected by mesh ID. Only debug builds check this.
! @endnote
!
! Changes:
!   - 2026-12-21: The routine has no arguments. It takes only the facets of
!     the boundary of the condition. Before, it copied all facets of the
!     domain connectivities in its argument `domConList`.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
!
! See also: [[NitscheBC_:GetStartIndex]], [[NitscheBC_:GetCellElem]]

INTERFACE
  MODULE SUBROUTINE obj_SetCellData(obj)
    CLASS(NitscheBC_), INTENT(INOUT) :: obj
    !! the boundary condition
  END SUBROUTINE obj_SetCellData
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetMinCellEntity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the smallest cell entity number
!
! This function returns the smallest entity number that has at least one
! facet. It returns 0 if there is no cell data.
!
! Changes:
!   - 2026-12-21: Entities without facets are skipped. Before, the result
!     was always 1.
!
! Returns:
!   ans : INTEGER(I4B) - smallest entity number, or 0
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
! - [test 3](|classes|NitscheBC/examples/GetMaxCellEntity_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetMinCellEntity(obj) RESULT(ans)
    CLASS(NitscheBC_), INTENT(IN) :: obj
    !! the boundary condition
    INTEGER(I4B) :: ans
    !! smallest entity number, or 0 if no cell data is set
  END FUNCTION obj_GetMinCellEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetMaxCellEntity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the largest cell entity number
!
! This function returns the largest entity number that has at least one
! facet. This is `SIZE(cellEntity) - 1`. It returns 0 if there is no cell
! data.
!
! Returns:
!   ans : INTEGER(I4B) - largest entity number, or 0
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
! - [test 3](|classes|NitscheBC/examples/GetMaxCellEntity_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetMaxCellEntity(obj) RESULT(ans)
    CLASS(NitscheBC_), INTENT(IN) :: obj
    !! the boundary condition
    INTEGER(I4B) :: ans
    !! largest entity number, or 0 if no cell data is set
  END FUNCTION obj_GetMaxCellEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                           IsCellEntityPresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks if a cell entity has at least one facet
!
! This function returns `.TRUE.` if the entity `entityNum` holds one
! or more facets. It returns `.FALSE.` if the entity is empty, if
! `entityNum` is less than 1 or too large, or if there is no cell data.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the entity is present
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
! - [test 3](|classes|NitscheBC/examples/GetMaxCellEntity_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsCellEntityPresent(obj, entityNum) RESULT(ans)
    CLASS(NitscheBC_), INTENT(IN) :: obj
    !! the boundary condition
    INTEGER(I4B), INTENT(IN) :: entityNum
    !! entity number
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the entity has facets
  END FUNCTION obj_IsCellEntityPresent
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetStartIndex@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the first index of a cell entity
!
! This function returns the position of the first facet of the entity
! `entityNum` in `cellElem` and `localFacetID`.
!
! @note
! `cellEntity` must be allocated and `entityNum` must lie between
! 1 and [[NitscheBC_:obj_GetMaxCellEntity]]. The routine does not check this.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - first index of the entity
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
!
! See also: [[NitscheBC_:obj_GetEndIndex]]

INTERFACE
  MODULE PURE FUNCTION obj_GetStartIndex(obj, entityNum) RESULT(ans)
    CLASS(NitscheBC_), INTENT(IN) :: obj
    !! the boundary condition
    INTEGER(I4B), INTENT(IN) :: entityNum
    !! entity number
    INTEGER(I4B) :: ans
    !! first index of the entity
  END FUNCTION obj_GetStartIndex
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetEndIndex@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the last index of a cell entity
!
! This function returns the position of the last facet of the entity
! `entityNum` in `cellElem` and `localFacetID`.
! For an empty entity, the result is one less than the start index.
!
! @note
! `cellEntity` must be allocated and `entityNum` must lie between
! 1 and [[NitscheBC_:obj_GetMaxCellEntity]]. The routine does not check this.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - last index of the entity
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
!
! See also: [[NitscheBC_:obj_GetStartIndex]]

INTERFACE
  MODULE PURE FUNCTION obj_GetEndIndex(obj, entityNum) RESULT(ans)
    CLASS(NitscheBC_), INTENT(IN) :: obj
    !! the boundary condition
    INTEGER(I4B), INTENT(IN) :: entityNum
    !! entity number
    INTEGER(I4B) :: ans
    !! last index of the entity
  END FUNCTION obj_GetEndIndex
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetCellElem@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the global cell number of a boundary facet
!
! This function returns `cellElem(indx)`.
! Use it with [[NitscheBC_:GetStartIndex]] and
! [[NitscheBC_:GetEndIndex]] to loop over the facets of a cell entity.
!
! @note
! `SetCellData` must be called first. The function does not check
! the range of `indx`.
! @endnote
!
! Changes:
!   - 2026-12-21: The argument `entityNum` is renamed to `indx`, because
!     it is the position of a facet and not an entity number.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
!
! See also: [[NitscheBC_:GetLocalFacetID]]

INTERFACE
  MODULE PURE FUNCTION obj_GetCellElem(obj, indx) RESULT(ans)
    CLASS(NitscheBC_), INTENT(IN) :: obj
    !! the boundary condition
    INTEGER(I4B), INTENT(IN) :: indx
    !! position of the facet in `cellElem`, from 1 to `SIZE(cellElem)`
    INTEGER(I4B) :: ans
    !! global cell number of the facet
  END FUNCTION obj_GetCellElem
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetLocalFacetID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the local facet number of a boundary facet
!
! This function returns `localFacetID(indx)`. This is the number
! of the facet inside its cell.
!
! @note
! `SetCellData` must be called first. The function does not check
! the range of `indx`.
! @endnote
!
! Changes:
!   - 2026-12-21: The argument `entityNum` is renamed to `indx`, because
!     it is the position of a facet and not an entity number.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/SetCellData_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/SetCellData_test_2.F90)
!
! See also: [[NitscheBC_:GetCellElem]]

INTERFACE
  MODULE PURE FUNCTION obj_GetLocalFacetID(obj, indx) RESULT(ans)
    CLASS(NitscheBC_), INTENT(IN) :: obj
    !! the boundary condition
    INTEGER(I4B), INTENT(IN) :: indx
    !! position of the facet in `localFacetID`, from 1 to
    !! `SIZE(localFacetID)`
    INTEGER(I4B) :: ans
    !! local number of the facet in its cell
  END FUNCTION obj_GetLocalFacetID
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetNitscheBCPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-27
! summary: Returns a pointer to one Nitsche condition of a list
!
! This function returns the pointer stored in entry `bcNo` of `bc`.
! If `bcNo` is absent, it returns the pointer of the last entry.
!
! @note
! `bcNo` must be between 1 and `SIZE(bc)`, and the pointer must be
! associated. Only debug builds check this.
! @endnote
!
! Changes:
!   - 2023-09-10
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/GetNitscheBCPointer_test_1.F90)
!
! See also: [[NitscheBCPointer_]]

INTERFACE
  MODULE FUNCTION obj_GetNitscheBCPointer(bc, bcNo) RESULT(ans)
    CLASS(NitscheBCPointer_), INTENT(IN) :: bc(:)
    !! list of Nitsche conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: bcNo
    !! index of the condition in `bc`; default is `SIZE(bc)`
    CLASS(NitscheBC_), POINTER :: ans
    !! pointer to the selected condition
  END FUNCTION obj_GetNitscheBCPointer
END INTERFACE

INTERFACE GetNitscheBCPointer
  MODULE PROCEDURE obj_GetNitscheBCPointer
END INTERFACE GetNitscheBCPointer

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Import Nitsche boundary conditions from a toml table
!
! Reads the array `tomlName` from `table`. Each entry of the array gives
! one boundary condition.
!
! If the array is missing, there is nothing to import. Then `obj` gets the
! size 0 if it is not allocated. If it is allocated, it stays as it is.
!
! If `obj` is not allocated, the routine allocates it. If `obj` is
! allocated, its size must equal the number of entries of the array. An
! associated `obj(ii)%ptr` must point to an object of type `NitscheBC_`.
! Only debug builds check this.
!
! The list of the boundary faces of each condition is ready after the
! import, so [[AbstractBC_:GetElemToFace]] can be used.
!
! Changes:
!   - 2026-12-11: set the list of the boundary faces
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|NitscheBC/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom, tomlName)
    TYPE(NitscheBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the boundary conditions read from the table
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the array `tomlName`
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain of the boundary conditions
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml array with the boundary conditions
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

INTERFACE NitscheBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml1
END INTERFACE NitscheBCImportFromToml

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Import Nitsche boundary conditions from a toml file
!
! Reads the toml file and then does the same as [[obj_ImportFromToml1]].
! Give the file either as the open file `afile` or by its name
! `filename`.
! If `printToml` is true, it first prints the array `tomlName`.
!
! Changes:
!   - 2026-12-21: `printToml` works.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/ImportFromToml_test_1.F90)
!   uses `filename`
! - [test 2](|classes|NitscheBC/examples/ImportFromToml_test_2.F90)
!   uses `printToml`
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, dom, tomlName, afile, filename, printToml)
    TYPE(NitscheBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the boundary conditions read from the file
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain of the boundary conditions
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml array with the boundary conditions
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the array `tomlName`, default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE NitscheBCImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE NitscheBCImportFromToml

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Displays an array of `NitscheBC_`
!
! This routine displays each entry of `obj`. The label of entry `i` is
! `msg` followed by the index `i`.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/NitscheBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(NitscheBC_), INTENT(IN) :: obj(:)
    !! the boundary conditions to display
    CHARACTER(*), INTENT(IN) :: msg
    !! label of the output
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit of the output; default is the standard output
  END SUBROUTINE obj_Display_Vector
END INTERFACE

INTERFACE NitscheBCDisplay
  MODULE PROCEDURE obj_Display_Vector
END INTERFACE NitscheBCDisplay

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Displays an array of `NitscheBCPointer_`
!
! This routine displays the condition of each entry of `obj`.
! The label of entry `i` is `msg` followed by the index `i`.
! It skips entries whose pointer is not associated.
!
! Examples
!
! - [test 1](|classes|NitscheBC/examples/NitscheBCDisplay_test_1.F90)
!
! See also: [[obj_Display_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(NitscheBCPointer_), INTENT(IN) :: obj(:)
    !! the pointers to the boundary conditions to display
    CHARACTER(*), INTENT(IN) :: msg
    !! label of the output
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit of the output; default is the standard output
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE

INTERFACE NitscheBCDisplay
  MODULE PROCEDURE obj_Display_Ptr_Vector
END INTERFACE NitscheBCDisplay

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE NitscheBC_Class
