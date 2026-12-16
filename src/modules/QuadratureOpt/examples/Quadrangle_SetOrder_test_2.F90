!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Quadrangle_SetOrder without arguments changes nothing
!
! Without order, order1 and order2 the options keep their orders and
! their mode (order or number of points). An empty order array counts
! as absent.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: homogeneous options keep their order
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Quadrangle_SetOrder(order=[2])
  CALL obj%Quadrangle_SetOrder()
  CALL obj%GetParam(order=order, isHomogeneous=isHomogeneous)
  CALL OK(ALL(order .EQ. 2) .AND. isHomogeneous, &
          "Quadrangle_SetOrder: no argument, homogeneous")
END BLOCK

! Test 2: options in number-of-points mode stay in that mode
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: nips(3)
  LOGICAL(LGT) :: isOrder, isNips
  CALL obj%Initiate(isHomogeneous=math%yes, nips=[3, 3, 3])
  CALL obj%Quadrangle_SetOrder()
  CALL obj%GetParam(nips=nips, isOrder=isOrder, isNips=isNips)
  CALL OK(isNips .AND. (.NOT. isOrder), &
          "Quadrangle_SetOrder: no argument, mode flags")
  CALL OK(ALL(nips .EQ. 3), "Quadrangle_SetOrder: no argument, nips")
END BLOCK

! Test 3: an empty array counts as absent
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3), noOrder(0)
  CALL obj%Quadrangle_SetOrder(order=[4])
  CALL obj%Quadrangle_SetOrder(order=noOrder)
  CALL obj%GetParam(order=order)
  CALL OK(ALL(order .EQ. 4), "Quadrangle_SetOrder: empty order")
END BLOCK

END PROGRAM main
