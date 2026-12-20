! This program is a part of EASIFEM library
! Copyright (C) (Since 2000)  Vikas Sharma, Ph.D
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

MODULE MeshFacetData_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE

PUBLIC :: MeshFacetData_
PUBLIC :: MeshFacetDataDeallocate

!----------------------------------------------------------------------------
!                                                             MeshFacetData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-18
! summary: Data storage for the facets shared by two meshes
!
! A mesh facet lies on the boundary of a mesh and touches another mesh.
! This type stores all such facets of one mesh pair.
! The mesh that owns the facets is the master mesh.
! The neighbouring mesh is the slave mesh.
!
! Each facet has a master cell and a slave cell.
! The slave cell lies in the slave mesh.
! The four arrays have the same size.
! Entry `i` of each array describes facet `i`.
!
! Use `Initiate` to allocate the arrays.
! Use `DEALLOCATE` to free them.
! The finalizer `obj_Final` calls `DEALLOCATE`.
!
! @note
! `masterMesh` and `slaveMesh` are not set by `Initiate`.
! Set them directly.
! @endnote
!
! See also: [[MeshFacetData_Class:obj_Initiate]]

TYPE MeshFacetData_
  INTEGER(I4B) :: masterMesh = 0
  !! number of the master mesh; default 0
  INTEGER(I4B) :: slaveMesh = 0
  !! number of the slave mesh; default 0
  INTEGER(I4B), ALLOCATABLE :: masterCellNumber(:)
  !! cell number in the master mesh, one entry per facet
  INTEGER(I4B), ALLOCATABLE :: slaveCellNumber(:)
  !! cell number in the slave mesh, one entry per facet
  INTEGER(I4B), ALLOCATABLE :: masterLocalFacetID(:)
  !! local facet number in the master cell, one entry per facet
  INTEGER(I4B), ALLOCATABLE :: slaveLocalFacetID(:)
  !! local facet number in the slave cell, one entry per facet
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate1
  !! Frees the four arrays and resets the mesh numbers
  FINAL :: obj_Final
  !! Finalizer, calls `DEALLOCATE`
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the facet data
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Allocates the four arrays
  PROCEDURE, PUBLIC, PASS(obj) :: isInitiated => obj_isInitiated
  !! Returns true if the arrays are allocated
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Returns the number of facets
END TYPE MeshFacetData_

!----------------------------------------------------------------------------
!                                                       Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-04-16
! summary:  Resets one `MeshFacetData_` object
!
! Frees `masterCellNumber`, `slaveCellNumber`, `masterLocalFacetID` and
! `slaveLocalFacetID`, if they are allocated.
! Sets `masterMesh` and `slaveMesh` to 0.
!
! Changes:
!   - 2026-12-20: The routine sets `masterMesh` and `slaveMesh` to 0.
!     Before, they kept their old values.
!
! Examples
!
! - [test 1](|classes|MeshFacetData/examples/Initiate_test_1.F90)
!
! See also: [[MeshFacetData_Class:obj_Deallocate2]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate1(obj)
    CLASS(MeshFacetData_), INTENT(INOUT) :: obj
    !! the object to free
  END SUBROUTINE obj_Deallocate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Finalizer of `MeshFacetData_`
!
! Calls `DEALLOCATE`. It also works for arrays of any rank.
!
! Examples
!
! - [test 1](|classes|MeshFacetData/examples/Final_test_1.F90)
!
! See also: [[MeshFacetData_Class:obj_Deallocate1]]

INTERFACE
  IMPURE ELEMENTAL MODULE SUBROUTINE obj_Final(obj)
    TYPE(MeshFacetData_), INTENT(INOUT) :: obj
    !! the object to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-04-16
! summary:  Frees a vector of `MeshFacetData_` objects
!
! Deallocates `obj`. The finalizer `obj_Final` frees each element.
! If `obj` is not allocated, it does nothing.
!
! Examples
!
! - [test 1](|classes|MeshFacetData/examples/MeshFacetDataDeallocate_test_1.F90)
! - [test 2](|classes|MeshFacetData/examples/Final_test_1.F90)
!   each element is freed once
!
! See also: [[MeshFacetData_Class:obj_Deallocate1]]

INTERFACE MeshFacetDataDeallocate
  MODULE SUBROUTINE obj_Deallocate2(obj)
    TYPE(MeshFacetData_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the vector to free; unallocated on return
  END SUBROUTINE obj_Deallocate2
END INTERFACE MeshFacetDataDeallocate

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Allocates the facet arrays for `n` facets
!
! Allocates `masterCellNumber`, `slaveCellNumber`, `masterLocalFacetID`
! and `slaveLocalFacetID`, each of size `n`, and sets them to zero.
! If the arrays exist already, it resizes them and sets them to zero.
! It does not change `masterMesh` and `slaveMesh`.
!
! Examples
!
! - [test 1](|classes|MeshFacetData/examples/Initiate_test_1.F90)
!
! See also: [[MeshFacetData_Class:obj_Deallocate1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, n)
    CLASS(MeshFacetData_), INTENT(INOUT) :: obj
    !! the object to initiate
    INTEGER(I4B), INTENT(IN) :: n
    !! number of facets; zero or more
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                        isInitiated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns true if the object is initiated
!
! The object counts as initiated when `masterCellNumber` is allocated.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `obj` is initiated
!
! Examples
!
! - [test 1](|classes|MeshFacetData/examples/Initiate_test_1.F90)
!
! See also: [[MeshFacetData_Class:obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_isInitiated(obj) RESULT(ans)
    CLASS(MeshFacetData_), INTENT(IN) :: obj
    !! the object to test
    LOGICAL(LGT) :: ans
    !! true if `obj` is initiated
  END FUNCTION obj_isInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Size@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the number of facets
!
! Returns the size of `masterCellNumber`.
! Returns 0 if `masterCellNumber` is not allocated.
!
! Returns:
!   ans : INTEGER(I4B) - number of facets
!
! Examples
!
! - [test 1](|classes|MeshFacetData/examples/Initiate_test_1.F90)
!
! See also: [[MeshFacetData_Class:obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_Size(obj) RESULT(ans)
    CLASS(MeshFacetData_), INTENT(IN) :: obj
    !! the facet data
    INTEGER(I4B) :: ans
    !! number of facets
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Displays the facet data
!
! Prints `msg`, then `masterMesh` and `slaveMesh`.
! For each array it prints whether it is allocated, and then the array
! itself if it is allocated.
!
! Changes:
!   - 2026-12-20: The routine also prints the flag of `slaveLocalFacetID`.
!     It does not print a fixed `elementType` line anymore.
!
! Examples
!
! - [test 1](|classes|MeshFacetData/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(MeshFacetData_), INTENT(IN) :: obj
    !! the facet data to display
    CHARACTER(*), INTENT(IN) :: msg
    !! title printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

END MODULE MeshFacetData_Class
