!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the order of accuracy for a quadrangle element
!
! Quadrangle_SetOrder sets the orders of directions 1 and 2 and
! switches the options to order mode.
!
! - order of size 1: one order, homogeneous options.
! - order of size 2: one order per direction, not homogeneous.
! - order1 and order2 together: as size 2.
! - only one of them: all directions if homogeneous, else that
!   direction.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: one order
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isHomogeneous, isOrder
  CALL obj%Quadrangle_SetOrder(order=[2])
  CALL obj%GetParam(order=order, isHomogeneous=isHomogeneous, &
                    isOrder=isOrder)
  CALL OK(ALL(order .EQ. 2) .AND. isHomogeneous, &
          "Quadrangle_SetOrder: size 1")
  CALL OK(isOrder, "Quadrangle_SetOrder: isOrder")
END BLOCK

! Test 2: one order per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Quadrangle_SetOrder(order=[2, 3])
  CALL obj%GetParam(order=order, isHomogeneous=isHomogeneous)
  CALL OK(order(1) .EQ. 2 .AND. order(2) .EQ. 3 .AND. &
          (.NOT. isHomogeneous), "Quadrangle_SetOrder: size 2")
END BLOCK

! Test 3: order1 and order2
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%Quadrangle_SetOrder(order1=4, order2=5)
  CALL obj%GetParam(order=order)
  CALL OK(order(1) .EQ. 4 .AND. order(2) .EQ. 5, &
          "Quadrangle_SetOrder: both scalars")
END BLOCK

! Test 4: only order2 on non-homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%Quadrangle_SetOrder(order=[2, 3])
  CALL obj%Quadrangle_SetOrder(order2=6)
  CALL obj%GetParam(order=order)
  CALL OK(order(1) .EQ. 2 .AND. order(2) .EQ. 6, &
          "Quadrangle_SetOrder: order2 only")
END BLOCK

! Test 5: only order1 on homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%Quadrangle_SetOrder(order=[2])
  CALL obj%Quadrangle_SetOrder(order1=7)
  CALL obj%GetParam(order=order)
  CALL OK(ALL(order .EQ. 7), &
          "Quadrangle_SetOrder: homogeneous, one scalar")
END BLOCK

END PROGRAM main
