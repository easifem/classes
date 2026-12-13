!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the order of accuracy of a QuadratureOpt
!
! SetOrder sets the order of each direction and switches the options
! to order mode: isOrder becomes true and isNips false.
!
! - If isHomogeneous is true, order(1) is used in all directions.
! - Otherwise order(i) sets direction i, and order1, order2, order3
!   set one direction. Do not pass the scalars when isHomogeneous is
!   true.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: homogeneous, the first entry for all directions
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isOrder, isNips
  CALL obj%SetParam(isHomogeneous=math%yes)
  CALL obj%SetNips(nips=[4])
  CALL obj%SetOrder(order=[3, 1])
  CALL obj%GetParam(order=order, isOrder=isOrder, isNips=isNips)
  CALL OK(ALL(order .EQ. 3), "SetOrder: homogeneous")
  CALL OK(isOrder .AND. (.NOT. isNips), "SetOrder: switches to order")
END BLOCK

! Test 2: not homogeneous, one entry per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetOrder(order=[1, 2, 3])
  CALL obj%GetParam(order=order)
  CALL OK(order(1) .EQ. 1 .AND. order(2) .EQ. 2 .AND. order(3) .EQ. 3, &
          "SetOrder: per direction")
END BLOCK

! Test 3: a scalar changes one direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetOrder(order=[1, 2, 3])
  CALL obj%SetOrder(order2=5)
  CALL obj%GetParam(order=order)
  CALL OK(order(1) .EQ. 1 .AND. order(2) .EQ. 5 .AND. order(3) .EQ. 3, &
          "SetOrder: order2")
END BLOCK

END PROGRAM main
