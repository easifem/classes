!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: One order on a quadrangle with one type per direction
!
! Quadrangle_SetOrder with one order sets both directions. If the two
! directions have different quadrature types, the options are not
! homogeneous, and GetTotalQuadraturePoints counts the points of each
! direction. With the same types the options stay homogeneous.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadrangleInterpolationUtility, ONLY: QuadratureNumber_Quadrangle
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre
INTEGER(I4B), PARAMETER :: gll = qp%GaussLegendreLobatto

CALL e%SetQuietMode(math%yes)

! Test 1: different types
BLOCK
  TYPE(QuadratureOpt_) :: obj
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Initiate(topoType=elemopt%quadrangle, nsd=2, xidim=2)
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gl, gll])
  CALL obj%Quadrangle_SetOrder(order=[3])
  CALL obj%GetParam(isHomogeneous=isHomogeneous)
  CALL OK(.NOT. isHomogeneous, &
          "Quadrangle_SetOrder: different types, not homogeneous")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          PRODUCT(QuadratureNumber_Quadrangle(p=3, q=3, quadType1=gl, &
                                              quadType2=gll)), &
          "Quadrangle_SetOrder: count with different types")
END BLOCK

! Test 2: same types
BLOCK
  TYPE(QuadratureOpt_) :: obj
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Initiate(topoType=elemopt%quadrangle, nsd=2, xidim=2)
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gll])
  CALL obj%Quadrangle_SetOrder(order=[3])
  CALL obj%GetParam(isHomogeneous=isHomogeneous)
  CALL OK(isHomogeneous, "Quadrangle_SetOrder: same types, homogeneous")
END BLOCK

END PROGRAM main
