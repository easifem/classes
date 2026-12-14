!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the options of a QuadratureOpt one direction at a time
!
! SetParam sets each parameter that is present and keeps the others.
! It does not reset the object. The scalar arguments ending in 1, 2
! or 3 set one direction; use them only when isHomogeneous is false.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam(isHomogeneous=math%no, &
                  quadratureType1=ipopt%GaussLegendre, &
                  quadratureType2=ipopt%GaussLegendreLobatto, &
                  order1=2, order2=3, alpha1=0.5_DFP, beta2=1.0_DFP, &
                  lambda3=0.25_DFP)

! Test 1: one quadrature type per direction
BLOCK
  INTEGER(I4B) :: qt(3)
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(qt(1) .EQ. ipopt%GaussLegendre, "SetParam: quadratureType1")
  CALL OK(qt(2) .EQ. ipopt%GaussLegendreLobatto, &
          "SetParam: quadratureType2")
END BLOCK

! Test 2: orders and the isOrder flag
BLOCK
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isOrder
  CALL obj%GetParam(order=order, isOrder=isOrder)
  CALL OK(order(1) .EQ. 2 .AND. order(2) .EQ. 3, "SetParam: orders")
  CALL OK(isOrder, "SetParam: isOrder")
END BLOCK

! Test 3: alpha, beta and lambda of one direction
BLOCK
  REAL(DFP) :: alpha(3), beta(3), lambda(3)
  CALL obj%GetParam(alpha=alpha, beta=beta, lambda=lambda)
  CALL OK(ABS(alpha(1) - 0.5_DFP) .LT. tol, "SetParam: alpha1")
  CALL OK(ABS(beta(2) - 1.0_DFP) .LT. tol, "SetParam: beta2")
  CALL OK(ABS(lambda(3) - 0.25_DFP) .LT. tol, "SetParam: lambda3")
  CALL OK(ABS(lambda(1) - 0.5_DFP) .LT. tol, "SetParam: lambda1 kept")
END BLOCK

! Test 4: a second call keeps the other values
BLOCK
  INTEGER(I4B) :: order(3), nsd
  CALL obj%SetParam(nsd=2)
  CALL obj%GetParam(order=order, nsd=nsd)
  CALL OK(nsd .EQ. 2, "SetParam: nsd")
  CALL OK(order(2) .EQ. 3, "SetParam: order kept")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
