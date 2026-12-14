!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset a QuadratureOpt to its default options
!
! Deallocate copies the default options into the object: not
! homogeneous, Gauss-Legendre in each direction, order and nips zero,
! alpha and beta zero, lambda 0.5.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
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

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendreLobatto], &
                  order=[4], lambda=[1.5_DFP], topoType=elemopt%line, &
                  nsd=1, xidim=1)
CALL obj%DEALLOCATE()

! Test 1: flags
BLOCK
  LOGICAL(LGT) :: isHomogeneous, isOrder, isNips
  CALL obj%GetParam(isHomogeneous=isHomogeneous, isOrder=isOrder, &
                    isNips=isNips)
  CALL OK(.NOT. isHomogeneous, "Deallocate: isHomogeneous")
  CALL OK(.NOT. isOrder, "Deallocate: isOrder")
  CALL OK(.NOT. isNips, "Deallocate: isNips")
END BLOCK

! Test 2: default values
BLOCK
  INTEGER(I4B) :: qt(3), order(3), nsd, topoType
  REAL(DFP) :: lambda(3)
  CALL obj%GetParam(quadratureType=qt, order=order, lambda=lambda, &
                    nsd=nsd, topoType=topoType)
  CALL OK(ALL(qt .EQ. ipopt%GaussLegendre), "Deallocate: quadratureType")
  CALL OK(ALL(order .EQ. 0), "Deallocate: order")
  CALL OK(ALL(ABS(lambda - 0.5_DFP) .LT. tol), "Deallocate: lambda")
  CALL OK(nsd .EQ. 0 .AND. topoType .EQ. 0, "Deallocate: nsd, topoType")
END BLOCK

END PROGRAM main
