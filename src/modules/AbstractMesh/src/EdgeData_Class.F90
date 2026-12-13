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

MODULE EdgeData_Class
USE GlobalData, ONLY: DFP, I4B, LGT
USE Display_Method, ONLY: Display, tostring
IMPLICIT NONE
PRIVATE
PUBLIC :: EdgeData_
PUBLIC :: EdgeData_Pointer
PUBLIC :: EdgeData_Deallocate
PUBLIC :: EdgeData_Display
PUBLIC :: EdgeData_lt
PUBLIC :: EdgeData_eq
PUBLIC :: EdgeData_SetID
PUBLIC :: EdgeData_Copy
PUBLIC :: Initiate
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: Display

INTERFACE Initiate
  MODULE PROCEDURE EdgeData_Initiate
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE EdgeData_Initiate
END INTERFACE

INTEGER(I4B), PARAMETER :: INT_SIZE_IN_TREE_DATA = 2

INTERFACE Display
  MODULE PROCEDURE EdgeData_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                              EdgeData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  TreeData stored at each node level

TYPE EdgeData_
  INTEGER(I4B) :: VALUE(INT_SIZE_IN_TREE_DATA)
  INTEGER(I4B) :: id = 0
END TYPE EdgeData_

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-07
! summary:  Copies an edge
! Copies the nodes and the id of `obj2` into `obj1`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)
!
! See also: [[EdgeData_Initiate]]

SUBROUTINE EdgeData_Copy(obj1, obj2)
  TYPE(EdgeData_), INTENT(INOUT) :: obj1
  !! edge that receives the copy
  TYPE(EdgeData_), INTENT(IN) :: obj2
  !! edge to copy

  obj1%VALUE = obj2%VALUE
  obj1%id = obj2%id
END SUBROUTINE EdgeData_Copy

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Resets an edge to its default values
! Sets both nodes and the id of the edge to 0.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)
!
! See also: [[EdgeData_Initiate]]

SUBROUTINE EdgeData_Deallocate(obj)
  TYPE(EdgeData_), INTENT(INOUT) :: obj
  !! edge to reset
  obj%VALUE = 0
  obj%id = 0
END SUBROUTINE EdgeData_Deallocate

!----------------------------------------------------------------------------
!                                                               Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Displays the nodes of an edge
! Writes the two nodes of the edge.
! The title is `msg` followed by the edge id in parentheses.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)

SUBROUTINE EdgeData_Display(obj, msg, unitno)
  TYPE(EdgeData_), INTENT(IN) :: obj
  !! edge to display
  CHARACTER(*), INTENT(IN) :: msg
  !! title written before the nodes
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit to write to; if absent, `Display` uses its default unit
  CALL Display(obj%VALUE, msg//"("//tostring(obj%id)//"):", unitno=unitno)
END SUBROUTINE EdgeData_Display

!----------------------------------------------------------------------------
!                                                                      lt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Tests if an edge is less than another edge
! Returns `.TRUE.` if the first node of `obj` is less than the first node
! of `obj2`.
! The second node and the id are not compared.
!
! Returns:
!   ans : LOGICAL(LGT) - result of the test
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)
!
! See also: [[EdgeData_eq]]

FUNCTION EdgeData_lt(obj, obj2) RESULT(ans)
  TYPE(EdgeData_), INTENT(IN) :: obj
  !! left edge
  TYPE(EdgeData_), INTENT(IN) :: obj2
  !! right edge
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if the first node of `obj` is less than that of `obj2`
  ans = obj%VALUE(1) .LT. obj2%VALUE(1)
END FUNCTION EdgeData_lt

!----------------------------------------------------------------------------
!                                                                      eq
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Tests if two edges are equal
! Returns `.TRUE.` if both nodes of `obj` equal those of `obj2`.
! The order of the nodes matters.
! The id is not compared.
!
! Returns:
!   ans : LOGICAL(LGT) - result of the test
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)
!
! See also: [[EdgeData_lt]]

FUNCTION EdgeData_eq(obj, obj2) RESULT(ans)
  TYPE(EdgeData_), INTENT(IN) :: obj
  !! left edge
  TYPE(EdgeData_), INTENT(IN) :: obj2
  !! right edge
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if both nodes are equal
  ans = ALL(obj%VALUE .EQ. obj2%VALUE)
END FUNCTION EdgeData_eq

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Sets the two nodes of an edge
! Sets the two nodes of the edge to `VALUE`.
! The id is not changed.
!
! The generic names `Initiate` and `ASSIGNMENT(=)` both call this routine.
! Hence `obj = VALUE` does the same as `CALL Initiate(obj, VALUE)`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)
!
! See also: [[EdgeData_Pointer]], [[EdgeData_Copy]]

SUBROUTINE EdgeData_Initiate(obj, VALUE)
  TYPE(EdgeData_), INTENT(INOUT) :: obj
  !! edge to set
  INTEGER(I4B), INTENT(IN) :: VALUE(INT_SIZE_IN_TREE_DATA)
  !! the two node numbers of the edge

  ! internal variables
  INTEGER(I4B) :: ii
  DO ii = 1, INT_SIZE_IN_TREE_DATA
    obj%VALUE(ii) = VALUE(ii)
  END DO
END SUBROUTINE EdgeData_Initiate

!----------------------------------------------------------------------------
!                                                       EdgeData_Pointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Returns a pointer to a new edge
! Allocates a new edge, sets its nodes to `VALUE` and returns a pointer
! to it.
! The id of the new edge has its default value, 0.
!
! @note
! The caller owns the new edge and must deallocate it.
! @endnote
!
! Returns:
!   ans : TYPE(`EdgeData_`), POINTER - the new edge
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)
!
! See also: [[EdgeData_Initiate]]

FUNCTION EdgeData_Pointer(VALUE) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: VALUE(INT_SIZE_IN_TREE_DATA)
  !! the two node numbers of the edge
  TYPE(EdgeData_), POINTER :: ans
  !! pointer to the new edge
  ALLOCATE (ans)
  CALL EdgeData_Initiate(ans, VALUE)
END FUNCTION EdgeData_Pointer

!----------------------------------------------------------------------------
!                                                                  SetID
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Sets the id of an edge
! Sets the id of `obj` to `id`.
! The nodes are not changed.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/EdgeData_Initiate_test_1.F90)

SUBROUTINE EdgeData_SetID(obj, id)
  TYPE(EdgeData_), INTENT(INOUT) :: obj
  !! edge to change
  INTEGER(I4B), INTENT(IN) :: id
  !! new id of the edge
  obj%id = id
END SUBROUTINE EdgeData_SetID

END MODULE EdgeData_Class
