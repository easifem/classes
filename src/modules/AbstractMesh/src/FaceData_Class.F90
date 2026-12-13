! This program is a part of EASIFEM library
! Copyright (C) (Since 2020)  Vikas Sharma, Ph.D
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

MODULE FaceData_Class
USE GlobalData, ONLY: DFP, I4B, LGT
USE Display_Method
IMPLICIT NONE
PRIVATE
PUBLIC :: FaceData_
PUBLIC :: FaceData_Pointer
PUBLIC :: FaceData_Deallocate
PUBLIC :: FaceData_Display
PUBLIC :: FaceData_lt
PUBLIC :: FaceData_eq
PUBLIC :: FaceData_SetID
PUBLIC :: FaceData_Copy
PUBLIC :: Initiate
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: Display

INTERFACE Initiate
  MODULE PROCEDURE FaceData_Initiate
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE FaceData_Initiate
END INTERFACE

INTEGER(I4B), PARAMETER :: INT_SIZE_IN_TREE_DATA = 4_I4B

INTERFACE Display
  MODULE PROCEDURE FaceData_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                              FaceData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  TreeData stored at each node level

TYPE FaceData_
  INTEGER(I4B) :: VALUE(INT_SIZE_IN_TREE_DATA) = 0_I4B
  INTEGER(I4B) :: id = 0
END TYPE FaceData_

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-07
! summary:  Copies a face
! Copies the nodes and the id of `obj2` into `obj1`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)
!
! See also: [[FaceData_Initiate]]

SUBROUTINE FaceData_Copy(obj1, obj2)
  TYPE(FaceData_), INTENT(INOUT) :: obj1
  !! face that receives the copy
  TYPE(FaceData_), INTENT(IN) :: obj2
  !! face to copy

  obj1%VALUE = obj2%VALUE
  obj1%id = obj2%id
END SUBROUTINE FaceData_Copy

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Resets a face to its default values
! Sets all nodes and the id of the face to 0.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)
!
! See also: [[FaceData_Initiate]]

SUBROUTINE FaceData_Deallocate(obj)
  TYPE(FaceData_), INTENT(INOUT) :: obj
  !! face to reset
  obj%VALUE = 0
  obj%id = 0
END SUBROUTINE FaceData_Deallocate

!----------------------------------------------------------------------------
!                                                               Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Displays the nodes of a face
! Writes the nodes of the face.
! The title is `msg` followed by the face id in parentheses.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)

SUBROUTINE FaceData_Display(obj, msg, unitno)
  TYPE(FaceData_), INTENT(IN) :: obj
  !! face to display
  CHARACTER(*), INTENT(IN) :: msg
  !! title written before the nodes
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit to write to; if absent, `Display` uses its default unit
  CALL Display(obj%VALUE, msg//"("//tostring(obj%id)//"):", unitno=unitno)
END SUBROUTINE FaceData_Display

!----------------------------------------------------------------------------
!                                                                      lt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Tests if a face is less than another face
! Returns `.TRUE.` if the first node of `obj` is less than the first node
! of `obj2`.
! The other nodes and the id are not compared.
!
! Returns:
!   ans : LOGICAL(LGT) - result of the test
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)
!
! See also: [[FaceData_eq]]

FUNCTION FaceData_lt(obj, obj2) RESULT(ans)
  TYPE(FaceData_), INTENT(IN) :: obj
  !! left face
  TYPE(FaceData_), INTENT(IN) :: obj2
  !! right face
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if the first node of `obj` is less than that of `obj2`
  ans = obj%VALUE(1) .LT. obj2%VALUE(1)
END FUNCTION FaceData_lt

!----------------------------------------------------------------------------
!                                                                      eq
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Tests if two faces are equal
! Returns `.TRUE.` if all nodes of `obj` equal those of `obj2`.
! The order of the nodes matters.
! The id is not compared.
!
! Returns:
!   ans : LOGICAL(LGT) - result of the test
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)
!
! See also: [[FaceData_lt]]

FUNCTION FaceData_eq(obj, obj2) RESULT(ans)
  TYPE(FaceData_), INTENT(IN) :: obj
  !! left face
  TYPE(FaceData_), INTENT(IN) :: obj2
  !! right face
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if all nodes are equal
  ans = ALL(obj%VALUE .EQ. obj2%VALUE)
END FUNCTION FaceData_eq

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Sets the nodes of a face
! Sets the first `SIZE(VALUE)` nodes of the face to `VALUE`.
! The other nodes and the id are not changed.
! A triangle face needs three nodes, so its fourth node stays 0.
!
! The generic names `Initiate` and `ASSIGNMENT(=)` both call this routine.
! Hence `obj = VALUE` does the same as `CALL Initiate(obj, VALUE)`.
!
! @note
! `VALUE` can have at most 4 entries.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)
!
! See also: [[FaceData_Pointer]], [[FaceData_Copy]]

SUBROUTINE FaceData_Initiate(obj, VALUE)
  TYPE(FaceData_), INTENT(INOUT) :: obj
  !! face to set
  INTEGER(I4B), INTENT(IN) :: VALUE(:)
  !! node numbers of the face, 3 or 4 entries

  ! internal variables
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(VALUE)
    obj%VALUE(ii) = VALUE(ii)
  END DO
END SUBROUTINE FaceData_Initiate

!----------------------------------------------------------------------------
!                                                       FaceData_Pointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Returns a pointer to a new face
! Allocates a new face, sets its nodes to `VALUE` and returns a pointer
! to it.
! The id of the new face has its default value, 0.
!
! @note
! The caller owns the new face and must deallocate it.
! @endnote
!
! Returns:
!   ans : TYPE(`FaceData_`), POINTER - the new face
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)
!
! See also: [[FaceData_Initiate]]

FUNCTION FaceData_Pointer(VALUE) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: VALUE(:)
  !! node numbers of the face, 3 or 4 entries
  TYPE(FaceData_), POINTER :: ans
  !! pointer to the new face
  ALLOCATE (ans)
  CALL FaceData_Initiate(ans, VALUE)
END FUNCTION FaceData_Pointer

!----------------------------------------------------------------------------
!                                                                  SetID
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Sets the id of a face
! Sets the id of `obj` to `id`.
! The nodes are not changed.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FaceData_Initiate_test_1.F90)

SUBROUTINE FaceData_SetID(obj, id)
  TYPE(FaceData_), INTENT(INOUT) :: obj
  !! face to change
  INTEGER(I4B), INTENT(IN) :: id
  !! new id of the face
  obj%id = id
END SUBROUTINE FaceData_SetID

END MODULE FaceData_Class
