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

MODULE Tree3R_Class
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                                   Tree3R_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Node of a tree that stores the coefficients of a three-term
! recurrence.
!
! Each node holds one pair of recurrence coefficients. It also holds
! pointers to a left and a right child node. The components are private.
! Use the type-bound procedures to work with the tree.
!
! A node of term `n > 1` allocates and owns its left child, the node of
! term `n-1`. Its right child is the node of term `n-2`. That node is
! the left child of the left child, so the node does not own it.
!
! @note
! A node counts as initiated when its `left` or `right` pointer is
! associated.
! @endnote
!
! See also: [[Tree3R_Class:obj_Initiate]]

TYPE :: Tree3R_
  PRIVATE
  INTEGER(I4B) :: n = 0
  !! number of the recurrence term this node stores
  REAL(DFP) :: leftCoeff = 0.0_DFP
  !! recurrence coefficient for the (n-1)th term
  REAL(DFP) :: rightCoeff = 0.0_DFP
  !! recurrence coefficient for the nth term
  CLASS(Tree3R_), POINTER :: left => NULL()
  !! left child node
  CLASS(Tree3R_), POINTER :: right => NULL()
  !! right child node
  LOGICAL(LGT) :: isLeftOwned = .FALSE.
  !! true if the node allocated its left child and must free it
CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Resets the node and frees the children it owns
  FINAL :: obj_Final
  !! Resets the node when it goes out of scope
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Builds the tree
  PROCEDURE, PUBLIC, PASS(obj) :: isInitiated => obj_isInitiated
  !! Returns true if the node has a child
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Prints the tree
END TYPE Tree3R_

PUBLIC :: Tree3R_

!----------------------------------------------------------------------------
!                                                            Tree3RPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a [[Tree3R_]].
!
! Use it to build arrays of pointers to trees.

TYPE :: Tree3RPointer_
  CLASS(Tree3R_), POINTER :: ptr => NULL()
  !! pointer to a tree node
END TYPE Tree3RPointer_

PUBLIC :: Tree3RPointer_

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Resets the tree.
!
! Sets `n` and both coefficients of the node to zero.
!
! If the node owns its left child (`n > 1`), it calls `Deallocate` on
! the left child and frees it.
!
! The node does not own its right child. The right child lies inside
! the left subtree, or it is `lastRight`. The node only nullifies the
! right pointer.
!
! @note
! The nodes passed as `lastLeft` and `lastRight` to `Initiate` are
! borrowed. `Deallocate` only nullifies the pointers to them. It does
! not change them, so they may go out of scope before the tree.
! @endnote
!
! Changes:
!
! - 2026-12-14: frees the left child that `Initiate` allocates.
! - 2026-12-14: no longer resets `lastLeft` and `lastRight`.
!
! Examples
!
! - [test 1](|classes|Tree3R/examples/Deallocate_test_1.F90)
! - [test 2](|classes|Tree3R/examples/Deallocate_test_2.F90)
!   borrowed leaves
! - [test 2](|classes|Tree3R/examples/Initiate_test_2.F90)
!   with `n = 3`
!
! See also: [[Tree3R_Class:obj_Initiate]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE obj_Deallocate(obj)
    CLASS(Tree3R_), INTENT(INOUT) :: obj
    !! tree to reset
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[Tree3R_]].
!
! The compiler calls it when a `Tree3R_` object goes out of scope. It
! calls `Deallocate`, which frees the owned nodes and leaves
! `lastLeft` and `lastRight` unchanged.
!
! See also: [[Tree3R_Class:obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(Tree3R_), INTENT(INOUT) :: obj
    !! tree to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Builds the tree of a three-term recurrence.
!
! If `obj` is already initiated, nothing changes.
!
! If `n` is 1, the node stores `leftCoeff(0)` and `rightCoeff(0)`. Its
! `left` and `right` pointers then point to `lastLeft` and `lastRight`.
!
! If `n` is greater than 1, the node stores `leftCoeff(n-1)` and
! `rightCoeff(n-1)`. It allocates its left child and calls `Initiate` on
! it with `n-1` and the first `n-1` coefficients. The node owns the left
! child. The right child points to the left child of the left child,
! which is the node of term `n-2`. For `n = 2` this is `lastLeft`.
!
! `Deallocate` frees the left children that `Initiate` allocates.
!
! Changes:
!
! - 2026-12-14: allocates the left child and sets the right child for
!   `n > 1`. Before, that case dereferenced a null pointer.
!
! Examples
!
! - [test 1](|classes|Tree3R/examples/Initiate_test_1.F90)
!   with `n = 1`
! - [test 2](|classes|Tree3R/examples/Initiate_test_2.F90)
!   with `n = 2` and `n = 3`
!
! See also: [[Tree3R_Class:obj_isInitiated]],
! [[Tree3R_Class:obj_Deallocate]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE obj_Initiate(obj, n, leftCoeff, rightCoeff, &
                                           lastLeft, lastRight)
    CLASS(Tree3R_), INTENT(INOUT) :: obj
    !! tree to be built
    INTEGER(I4B), INTENT(IN) :: n
    !! number of recurrence terms
    REAL(DFP), INTENT(IN) :: leftCoeff(0:n - 1)
    !! recurrence coefficients for the (n-1)th term
    REAL(DFP), INTENT(IN) :: rightCoeff(0:n - 1)
    !! recurrence coefficients for the nth term
    CLASS(Tree3R_), TARGET, INTENT(IN) :: lastLeft
    !! left element at the bottom of the tree
    CLASS(Tree3R_), TARGET, INTENT(IN) :: lastRight
    !! right element at the bottom of the tree
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             isInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Returns true if the tree is initiated.
!
! The tree is initiated when its `left` or `right` pointer is
! associated.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the tree is initiated
!
! Examples
!
! - [test 1](|classes|Tree3R/examples/isInitiated_test_1.F90)
!
! See also: [[Tree3R_Class:obj_Initiate]]

INTERFACE
  MODULE ELEMENTAL FUNCTION obj_isInitiated(obj) RESULT(ans)
    CLASS(Tree3R_), INTENT(IN) :: obj
    !! tree to check
    LOGICAL(LGT) :: ans
    !! true if the tree is initiated
  END FUNCTION obj_isInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Prints the recurrence tree.
!
! Prints `msg`, then `n` and the two coefficients of the node. Then it
! prints the left and right children, if they exist. The text `left=`
! or `right=` comes before each child.
!
! Examples
!
! - [test 1](|classes|Tree3R/examples/Display_test_1.F90)
!
! See also: [[Tree3R_Class:obj_Initiate]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(Tree3R_), INTENT(IN) :: obj
    !! tree to print
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! title printed before the tree
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to print to, optional
  END SUBROUTINE obj_Display
END INTERFACE

END MODULE Tree3R_Class
