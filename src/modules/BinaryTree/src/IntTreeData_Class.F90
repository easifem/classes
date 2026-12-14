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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Integer data stored at each node of a binary tree
!
! This module defines `IntTreeData_`, a type that holds one integer.
! It also defines the routines a binary tree needs to use the type.
! These are `Initiate`, display, comparison and deallocation.
! [[IntBinaryTree_Class]] uses this module for its node values.

MODULE IntTreeData_Class
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: IntTreeData_
PUBLIC :: IntTreeData_Pointer
PUBLIC :: IntTreeData_DEALLOCATE
PUBLIC :: IntTreeData_Display
PUBLIC :: IntTreeData_lt
PUBLIC :: IntTreeData_eq

INTERFACE Initiate
  MODULE PROCEDURE IntTreeData_Initiate
END INTERFACE Initiate
PUBLIC :: Initiate

!----------------------------------------------------------------------------
!                                                              IntTreeData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  TreeData stored at each node level
!
! This type holds one integer.
! A binary tree uses it as the value stored at each node.
! The tree orders the values with [[IntTreeData_lt]] and
! [[IntTreeData_eq]].
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/IntTreeData_Initiate_test_1.F90)

TYPE IntTreeData_
  INTEGER(I4B) :: VALUE = 0
  !! the stored integer, default 0
END TYPE IntTreeData_

CONTAINS

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Deallocate tree data
!
! This routine resets the stored integer to 0.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/IntTreeData_Initiate_test_1.F90)

SUBROUTINE IntTreeData_Deallocate(obj)
  TYPE(IntTreeData_), INTENT(INOUT) :: obj
  !! the data to reset
  obj%VALUE = 0
END SUBROUTINE IntTreeData_Deallocate

!----------------------------------------------------------------------------
!                                                               Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Display data
!
! This routine prints the stored integer, after the message `msg`.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/IntTreeData_Initiate_test_1.F90)

SUBROUTINE IntTreeData_Display(obj, msg, unitno)
  TYPE(IntTreeData_), INTENT(IN) :: obj
  !! the data to print
  CHARACTER(*), INTENT(IN) :: msg
  !! message printed with the value
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output; if absent, the standard output
  CALL Display(obj%VALUE, msg, unitno=unitno)
END SUBROUTINE IntTreeData_Display

!----------------------------------------------------------------------------
!                                                                      lt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Lesser than
!
! This function tests if the integer of `obj` is smaller than the
! integer of `obj2`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `obj` is smaller than `obj2`
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/IntTreeData_eq_test_1.F90)

FUNCTION IntTreeData_lt(obj, obj2) RESULT(ans)
  TYPE(IntTreeData_), INTENT(IN) :: obj
  !! left operand
  TYPE(IntTreeData_), INTENT(IN) :: obj2
  !! right operand
  LOGICAL(LGT) :: ans
  !! result of the comparison
  ans = obj%VALUE .LT. obj2%VALUE
END FUNCTION IntTreeData_lt

!----------------------------------------------------------------------------
!                                                                      eq
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  equality
!
! This function tests if `obj` and `obj2` hold the same integer.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the two integers are equal
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/IntTreeData_eq_test_1.F90)

FUNCTION IntTreeData_eq(obj, obj2) RESULT(ans)
  TYPE(IntTreeData_), INTENT(IN) :: obj
  !! left operand
  TYPE(IntTreeData_), INTENT(IN) :: obj2
  !! right operand
  LOGICAL(LGT) :: ans
  !! result of the comparison
  ans = obj%VALUE .EQ. obj2%VALUE
END FUNCTION IntTreeData_eq

!----------------------------------------------------------------------------
!                                                               Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Initiate
!
! This routine stores `VALUE` in `obj`.
! It is available through the generic name `Initiate`.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/IntTreeData_Initiate_test_1.F90)

SUBROUTINE IntTreeData_Initiate(obj, VALUE)
  TYPE(IntTreeData_), INTENT(INOUT) :: obj
  !! the data to set
  INTEGER(I4B), INTENT(IN) :: VALUE
  !! the integer to store
  obj%VALUE = VALUE
END SUBROUTINE IntTreeData_Initiate

!----------------------------------------------------------------------------
!                                                                      eq
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Returns a pointer to a new `IntTreeData_` holding `VALUE`
!
! This function allocates a new `IntTreeData_` object.
! It stores `VALUE` in the object and returns a pointer to it.
!
! @note
! The caller owns the new object.
! The caller must deallocate the pointer when it is no longer needed.
! @endnote
!
! Returns:
!   ans : pointer to `IntTreeData_` - the new object holding `VALUE`
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/IntTreeData_Initiate_test_1.F90)
!
! See also: [[IntTreeData_Initiate]]

FUNCTION IntTreeData_Pointer(VALUE) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: VALUE
  !! the integer to store
  TYPE(IntTreeData_), POINTER :: ans
  !! pointer to the newly allocated object
  ALLOCATE (ans)
  CALL IntTreeData_Initiate(ans, VALUE)
END FUNCTION IntTreeData_Pointer

END MODULE IntTreeData_Class
