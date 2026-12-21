! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

MODULE OneDimDomain_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE
PRIVATE
PUBLIC :: OneDimDomain_

!----------------------------------------------------------------------------
!                                                             OneDimDomain_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: This class contains the one dimensional domain

TYPE :: OneDimDomain_
  PRIVATE
  LOGICAL(LGT) :: isInit = math%no
  !! is the object initialized
  LOGICAL(LGT) :: isElemLengthUniform = math%no
  !! is the element length uniform in the domain
  REAL(DFP) :: domain(2) = math%zero
  !! domain(1) is the start point
  !! domain(2) is the end point
  INTEGER(I4B) :: totalElements = math%zero_i
  !! total number of elements in the domain
  INTEGER(I4B) :: totalNodes = math%zero_i
  !! total number of nodes in the domain
  REAL(DFP), ALLOCATABLE :: elemLength(:)
  !! length of each element.
  !! Its size equals `totalElements`.
  !! If `isElemLengthUniform` is true, its size is 1.
  REAL(DFP), ALLOCATABLE :: nodeCoord(:)
  !! node coordinates, its size is `totalNodes`

CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate the object with `totalElements`
  PROCEDURE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate the object with `elemLength`
  PROCEDURE, PASS(obj) :: Initiate3 => obj_Initiate3
  !! Initiate the object with `totalElements` and `elemLength`
  GENERIC, PUBLIC :: Initiate => Initiate1, &
    Initiate2, Initiate3

  !@TomlMethods
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import parameters from a TOML file
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import parameters from a TOML file with a different structure
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Generic method for importing from toml files
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the object

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the parameters of the object
  PROCEDURE, PUBLIC, PASS(obj) :: SetDomain => obj_SetDomain
  !! Set `obj%domain`
  PROCEDURE, PUBLIC, PASS(obj) :: ChangeDomain => obj_ChangeDomain
  !! Change `obj%domain`
  PROCEDURE, PUBLIC, PASS(obj) :: SetTotalElements => obj_SetTotalElements
  !! Set `obj%totalElements`
  PROCEDURE, PUBLIC, PASS(obj) :: SetTotalNodes => obj_SetTotalNodes
  !! Set `obj%totalNodes`
  PROCEDURE, PASS(obj) :: SetElemLength1 => obj_SetElemLength1
  !! Set the entire `elemLength` array
  !! `obj%elemLength = value`
  PROCEDURE, PASS(obj) :: SetElemLength2 => obj_SetElemLength2
  !! Set a single element length
  !! `obj%elemLength(indx) = value`
  GENERIC, PUBLIC :: SetElemLength => SetElemLength1, &
    SetElemLength2
  PROCEDURE, PUBLIC, PASS(obj) :: SetNodeCoord => obj_SetNodeCoord
  !! set the nodal coordinates

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetDomain => obj_GetDomain
  !! Get the domain of the object
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalElements => obj_GetTotalElements
  !! Get the total number of elements in the object
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalNodes => obj_GetTotalNodes
  !! Get the total number of nodes in the object
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemLength => obj_GetElemLength
  !! Get an entry from the  element length array
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemNumber => &
    obj_GetLocalElemNumber
  !! Get the local element number from the global element number
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalNodeNumber => &
    obj_GetLocalNodeNumber
  !! Get the local node number from the global node number
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalVertexNodes => &
    obj_GetTotalVertexNodes
  !! Get the total number of vertex in object
  PROCEDURE, PUBLIC, PASS(obj) :: GetConnectivity_ => obj_GetConnectivity_
  !! Get connectivity of the element without any allocation
  PROCEDURE, PUBLIC, PASS(obj) :: IsElementPresent => obj_IsElementPresent
  !! Is element present.
  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeCoord => obj_GetNodeCoord
  !! Get nodal coordinates
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemNumFromCoord => &
    obj_GetElemNumFromCoord
  !! Get element number which contains a given node coord

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the contents of the object
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayMeshInfo => obj_DisplayMeshInfo
  !! Display mesh info
END TYPE OneDimDomain_

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-22
! summary: Initiates the domain with a number of uniform elements
!
! This routine initiates `obj` on `domain` with `totalElements`
! elements of equal length. The number of nodes is `totalElements + 1`.
! It computes the node coordinates.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/Initiate_test_1.F90)
!
! See also: [[OneDimDomain_:Initiate2]], [[OneDimDomain_:Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, domain, totalElements)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    REAL(DFP), INTENT(IN) :: domain(2)
    !! `domain(1)` is the start point, `domain(2)` is the end point
    INTEGER(I4B), INTENT(IN) :: totalElements
    !! total number of elements in the domain
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-22
! summary: Initiates the domain with uniform elements of a given length
!
! This routine initiates `obj` on `domain` with elements of equal length.
! The number of elements is the integer nearest to
! `(domain(2) - domain(1)) / elemLength`, at least 1. The number of nodes
! is one more.
!
! @note
! The last node is always at `domain(2)`. If the domain length is not a
! multiple of `elemLength`, the routine adapts the element length.
! @endnote
!
! Changes:
!   - 2026-12-20: The number of elements is rounded, not cut, and the
!     elements always cover the domain
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/Initiate_test_1.F90)
!
! See also: [[OneDimDomain_:Initiate1]], [[OneDimDomain_:Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, domain, elemLength)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    REAL(DFP), INTENT(IN) :: domain(2)
    !! `domain(1)` is the start point, `domain(2)` is the end point
    REAL(DFP), INTENT(IN) :: elemLength
    !! wanted length of every element
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-22
! summary: Initiates the domain with a length for each element
!
! This routine initiates `obj` on `domain` with `totalElements`
! elements. The number of nodes is `totalElements + 1`.
!
! If `elemLength` has one entry, all elements have that length.
! Otherwise, element `i` gets the length `elemLength(i)`.
!
! @note
! The routine does not check that the lengths add up to the size of
! `domain`. In debug builds it raises an error if `elemLength` has more than
! one entry but fewer than `totalElements`.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine computes the node coordinates also if
!     `elemLength` has one entry
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/Initiate_test_1.F90)
!
! See also: [[OneDimDomain_:Initiate1]], [[OneDimDomain_:Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate3(obj, domain, totalElements, elemLength)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    REAL(DFP), INTENT(IN) :: domain(2)
    !! `domain(1)` is the start point, `domain(2)` is the end point
    INTEGER(I4B), INTENT(IN) :: totalElements
    !! total number of elements in the domain
    REAL(DFP), INTENT(IN) :: elemLength(:)
    !! length of each element.
    !! If its size is 1, all elements have this length.
    !! Otherwise, the routine uses entries 1 to `totalElements`.
  END SUBROUTINE obj_Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Resets the object and frees its arrays
!
! This routine sets `domain`, `totalElements` and `totalNodes` to zero. It
! sets `isInit` and `isElemLengthUniform` to false.
! It deallocates `elemLength` and `nodeCoord`.
!
! Changes:
!   - 2026-12-20: The routine also resets `isInit` and frees `nodeCoord`
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Displays the contents of the object
!
! This routine prints the message `msg`, if present, and then `isInit`.
! If the object is not initiated, it stops there.
!
! Otherwise it also prints `isElemLengthUniform`, `domain`,
! `totalElements` and `totalNodes`. It prints `elemLength` and
! `nodeCoord` with their sizes if they have memory.
!
! Changes:
!   - 2026-12-20: `msg` can be absent
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/Display_test_1.F90)
!
! See also: [[OneDimDomain_:DisplayMeshInfo]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
    !! If absent, the routine writes to the standard output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 SetParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Sets the parameters of the object that are present
!
! This routine sets each argument that is present and leaves the others
! unchanged. It calls [[OneDimDomain_:SetDomain]],
! [[OneDimDomain_:SetTotalElements]], [[OneDimDomain_:SetTotalNodes]]
! and [[OneDimDomain_:SetElemLength1]] in this order.
!
! @note
! This routine does not check that the values agree with each other.
! It does not update the node coordinates.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/SetParam_test_1.F90)
!
! See also: [[OneDimDomain_:SetDomain]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, domain, totalElements, totalNodes, &
                                 elemLength)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    REAL(DFP), OPTIONAL, INTENT(IN) :: domain(2)
    !! start and end points
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: totalElements
    !! total number of elements
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: totalNodes
    !! total number of nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: elemLength(:)
    !! length of each element
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  SetDomain
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Sets the start and end points of the domain
!
! This routine stores `domain` in `obj` and does nothing else.
! It does not update the element lengths or the node coordinates.
!
! @note
! To change the domain and update the mesh, use
! [[OneDimDomain_:ChangeDomain]].
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/SetDomain_test_1.F90)
!
! See also: [[OneDimDomain_:ChangeDomain]], [[OneDimDomain_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetDomain(obj, domain)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    REAL(DFP), INTENT(IN) :: domain(2)
    !! `domain(1)` is the start point, `domain(2)` is the end point
  END SUBROUTINE obj_SetDomain
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ChangeDomain
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Changes the start and end points of the domain
!
! This routine stores the new end points in `obj` and recomputes the
! node coordinates.
! It scales the element lengths, so the last node is at the new end point.
!
! Changes:
!   - 2026-12-20: The routine also scales elements of different lengths
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/ChangeDomain_test_1.F90)
!
! See also: [[OneDimDomain_:SetDomain]],
! [[OneDimDomain_:SetNodeCoord]]

INTERFACE
  MODULE SUBROUTINE obj_ChangeDomain(obj, domain)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    REAL(DFP), INTENT(IN) :: domain(2)
    !! `domain(1)` is the new start point, `domain(2)` is the new end point
  END SUBROUTINE obj_ChangeDomain
END INTERFACE

!----------------------------------------------------------------------------
!                                                           SetTotalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Sets the total number of elements
!
! This routine stores `totalElements` in `obj`.
! It does not change the element lengths or the number of nodes.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/SetTotalElements_test_1.F90)
!
! See also: [[OneDimDomain_:GetTotalElements]]

INTERFACE
  MODULE SUBROUTINE obj_SetTotalElements(obj, totalElements)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: totalElements
    !! total number of elements
  END SUBROUTINE obj_SetTotalElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                              SetTotalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Sets the total number of nodes
!
! This routine stores `totalNodes` in `obj`.
! It does not change the node coordinates.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/SetTotalNodes_test_1.F90)
!
! See also: [[OneDimDomain_:GetTotalNodes]]

INTERFACE
  MODULE SUBROUTINE obj_SetTotalNodes(obj, totalNodes)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: totalNodes
    !! total number of nodes
  END SUBROUTINE obj_SetTotalNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetElemLength@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Sets the lengths of all elements
!
! This routine copies `VALUE` into the element length array.
! It allocates the array with the size of `VALUE`, also if it exists.
! One entry makes the element lengths uniform.
!
! @note
! It does not change the node coordinates.
! @endnote
!
! @note
! In debug builds the routine raises an error if the size of `VALUE` is
! neither 1 nor `totalElements`.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine works on an initiated object, and it sets
!     `isElemLengthUniform`
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/SetElemLength_test_1.F90)
!
! See also: [[OneDimDomain_:SetElemLength2]]

INTERFACE
  MODULE SUBROUTINE obj_SetElemLength1(obj, VALUE)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! length of each element
    !! One entry means all elements have that length
  END SUBROUTINE obj_SetElemLength1
END INTERFACE

!---------------------------------------------------------------------------
!                                                      SetElemLength@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Sets the length of one element
!
! This routine sets entry `indx` of the element length array to `VALUE`.
!
! @note
! The object must have one length per element. In debug builds the routine
! raises an error if the lengths are uniform or if `indx` is out of range.
! It does not change the node coordinates.
! @endnote
!
! Changes:
!   - 2026-12-20: Debug builds check the lower bound of `indx` and uniform
!     lengths
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/SetElemLength_test_1.F90)
!
! See also: [[OneDimDomain_:SetElemLength1]]

INTERFACE
  MODULE SUBROUTINE obj_SetElemLength2(obj, indx, VALUE)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the element, from 1 to `totalElements`
    REAL(DFP), INTENT(IN) :: VALUE
    !! new length of the element
  END SUBROUTINE obj_SetElemLength2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetNodeCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-08-27
! summary: Computes the node coordinates
!
! This routine computes the coordinates of all nodes of `obj`.
! The first node is at the start point of the domain.
! Each next node lies one element length further.
!
! Set the domain, `totalNodes` and the element lengths before you call it.
!
! @note
! The routine allocates `nodeCoord` with `totalNodes` entries.
! It replaces any earlier coordinates.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/SetNodeCoord_test_1.F90)
!
! See also: [[OneDimDomain_:SetTotalNodes]],
! [[OneDimDomain_:SetElemLength1]]

INTERFACE
  MODULE SUBROUTINE obj_SetNodeCoord(obj)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object
  END SUBROUTINE obj_SetNodeCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 GetDomain
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Returns the start and end points of the domain
!
! This function returns the two end points of the domain.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetDomain_test_1.F90)
!
! See also: [[OneDimDomain_:SetDomain]]

INTERFACE
  MODULE FUNCTION obj_GetDomain(obj) RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    REAL(DFP) :: ans(2)
    !! `ans(1)` is the start point, `ans(2)` is the end point
  END FUNCTION obj_GetDomain
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetTotalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Returns the total number of elements
!
! This function returns the number of elements stored in `obj`.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetTotalElements_test_1.F90)
!
! See also: [[OneDimDomain_:SetTotalElements]],
! [[OneDimDomain_:IsElementPresent]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElements(obj) RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B) :: ans
    !! total number of elements
  END FUNCTION obj_GetTotalElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetTotalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Returns the total number of nodes
!
! This function returns the number of nodes stored in `obj`.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetTotalNodes_test_1.F90)
!
! See also: [[OneDimDomain_:SetTotalNodes]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodes(obj) RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B) :: ans
    !! total number of nodes
  END FUNCTION obj_GetTotalNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetElemLength
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Returns the length of one element
!
! This function returns the length of the element `globalElement`.
! If all elements have the same length, it returns that length.
!
! @note
! The function does not check that `globalElement` is in range.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetElemLength_test_1.F90)
!
! See also: [[OneDimDomain_:SetElemLength1]]

INTERFACE
  MODULE FUNCTION obj_GetElemLength(obj, globalElement, islocal) RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! reserved; the function does not use it
    REAL(DFP) :: ans
    !! length of the element
  END FUNCTION obj_GetElemLength
END INTERFACE

!----------------------------------------------------------------------------
!                                                            DisplayMeshInfo
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Displays a short summary of the domain mesh
!
! This routine prints the message `msg`, if present, then `domain`,
! `totalNodes`, `isElemLengthUniform` and `totalElements`.
! If `elemLength` has memory, it also prints its size.
! It does not print the array values.
!
! Changes:
!   - 2026-12-20: `msg` can be absent
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/DisplayMeshInfo_test_1.F90)
!
! See also: [[OneDimDomain_:Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayMeshInfo(obj, msg, unitno)
    CLASS(OneDimDomain_), INTENT(in) :: obj
    !! the domain object
    CHARACTER(*), OPTIONAL, INTENT(in) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
    !! If absent, the routine writes to the standard output
  END SUBROUTINE obj_DisplayMeshInfo
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Initiates the object from a TOML table
!
! This routine first deallocates `obj`. It then reads these keys from
! `table` and calls `Initiate`.
!
! - `domain`: the start and end points, two real numbers.
! - `totalElements`: the number of elements.
! - `elemLength`: one length or one length per element.
!
! The keys select the form of `Initiate`:
!
! 1. `domain` and a single `elemLength` give uniform elements of that
!    length. The routine then ignores `totalElements`.
! 2. `domain`, `totalElements` and an `elemLength` list give one length
!    per element.
! 3. `domain` and `totalElements` give uniform elements.
!
! @note
! Other key combinations initiate nothing. In a debug build they raise
! an error.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine uses an `elemLength` list. Before, it made
!     uniform elements
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/ImportFromToml_test_1.F90)
!
! See also: [[OneDimDomain_:Initiate1]], [[OneDimDomain_:Initiate2]],
! [[OneDimDomain_:Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object to initiate
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the TOML table that holds the keys
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Initiates the object from a named table of a TOML file
!
! This routine reads a TOML file and finds the table called `tomlName`.
! It then initiates `obj` from that table.
!
! Pass either an open file `afile` or a file name `filename`.
! The table content follows [[OneDimDomain_:ImportFromToml1]].
!
! Changes:
!   - 2026-12-20: The routine uses `printToml`
!
! Examples
!
! - [test 2](|classes|OneDimDomain/examples/ImportFromToml_test_2.F90)
!
! See also: [[OneDimDomain_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(OneDimDomain_), INTENT(INOUT) :: obj
    !! the domain object to initiate
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table in the TOML file
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! an open TOML file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the TOML file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, prints the table; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           IsElementPresent
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks whether an element number belongs to the domain
!
! This function returns `.TRUE.` if `globalElement` lies between 1 and the
! total number of elements. Otherwise it returns `.FALSE.`.
!
! Changes:
!   - 2026-12-20: The result is false for zero and negative numbers
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/IsElementPresent_test_1.F90)
!
! See also: [[OneDimDomain_:GetTotalElements]]

INTERFACE
  MODULE FUNCTION obj_IsElementPresent(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! reserved; the function does not use it
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the element is present
  END FUNCTION obj_IsElementPresent
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetLocalElemNumber@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the local element number
!
! This function returns the local number of the element `globalElement`.
! In a one dimensional domain the local and global numbers are equal.
! The routine returns `globalElement`.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetLocalElemNumber_test_1.F90)
!
! See also: [[OneDimDomain_:GetLocalNodeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetLocalElemNumber(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! reserved; the function does not use it
    INTEGER(I4B) :: ans
    !! local element number, equal to `globalElement`
  END FUNCTION obj_GetLocalElemNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetLocalNodeNumber@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the local node number
!
! This function returns the local number of the node `globalNode`.
! In a one dimensional domain the local and global numbers are equal.
! The routine returns `globalNode`.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetLocalNodeNumber_test_1.F90)
!
! See also: [[OneDimDomain_:GetLocalElemNumber]]

INTERFACE
  MODULE FUNCTION obj_GetLocalNodeNumber(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! reserved; the function does not use it
    INTEGER(I4B) :: ans
    !! local node number, equal to `globalNode`
  END FUNCTION obj_GetLocalNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalVertexNodes@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the total number of vertex nodes
!
! This function returns the number of vertex nodes of `obj`.
! Every node of a one dimensional domain is a vertex node.
! The result equals the total number of nodes.
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetTotalVertexNodes_test_1.F90)
!
! See also: [[OneDimDomain_:GetTotalNodes]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes(obj) RESULT(ans)
    CLASS(OneDimDomain_), INTENT(in) :: obj
    !! the domain object
    INTEGER(I4B) :: ans
    !! total number of vertex nodes
  END FUNCTION obj_GetTotalVertexNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetConnectivity_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-21
! summary: Returns the node numbers of one element
!
! This routine writes the two node numbers of the element
! `globalElement` into `ans`.
! The first node is the local element number.
! The second node is the next number.
! The routine does not allocate memory.
!
! @note
! `ans` must hold at least two entries. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetConnectivity__test_1.F90)
!
! See also: [[OneDimDomain_:GetLocalElemNumber]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity_(obj, globalElement, ans, tsize, &
                                         opt, islocal)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! node numbers of the element; the routine writes `ans(1:2)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of nodes written to `ans`, always 2
    CHARACTER(*), OPTIONAL, INTENT(IN) :: opt
    !! not used; an element has only vertex nodes.
    !! It gives the same arguments as the other mesh classes.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! reserved; the routine does not use it
  END SUBROUTINE obj_GetConnectivity_
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNodeCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-08-27
! summary: Returns the coordinate of one node
!
! This function returns the coordinate of the node `globalNode`.
!
! @note
! Call `SetNodeCoord` first to fill the coordinates.
! The function does not check that `globalNode` is in range.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetNodeCoord_test_1.F90)
!
! See also: [[OneDimDomain_:SetNodeCoord]]

INTERFACE
  MODULE FUNCTION obj_GetNodeCoord(obj, globalNode, islocal) RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! reserved; the function does not use it
    REAL(DFP) :: ans
    !! coordinate of the node
  END FUNCTION obj_GetNodeCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetElemNumFromCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finds the element that contains a coordinate
!
! This function returns the number of the element that contains the
! point `nodeCoord`.
! It returns -1 if the point lies outside the domain.
! A point on the shared node of two elements belongs to either one.
!
! @note
! Call `SetNodeCoord` first to fill the coordinates.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimDomain/examples/GetElemNumFromCoord_test_1.F90)
!
! See also: [[OneDimDomain_:GetNodeCoord]]

INTERFACE
  MODULE FUNCTION obj_GetElemNumFromCoord(obj, nodeCoord) RESULT(ans)
    CLASS(OneDimDomain_), INTENT(IN) :: obj
    !! the domain object
    REAL(DFP), INTENT(IN) :: nodeCoord
    !! coordinate of the point
    INTEGER(I4B) :: ans
    !! element number, or -1 if the point is outside the domain
  END FUNCTION obj_GetElemNumFromCoord
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE OneDimDomain_Class
