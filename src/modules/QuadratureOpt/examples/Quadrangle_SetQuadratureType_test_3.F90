!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: One type on a quadrangle with one order per direction
!
! Quadrangle_SetQuadratureType with one type sets both directions. If
! the two directions have different orders, the options are not
! homogeneous, and GetTotalQuadraturePoints counts the points of each
! direction. The same holds for different numbers of points.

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

CALL e%SetQuietMode(math%yes)

! Test 1: different orders
BLOCK
  TYPE(QuadratureOpt_) :: obj
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Initiate(topoType=elemopt%quadrangle, nsd=2, xidim=2)
  CALL obj%Quadrangle_SetOrder(order=[2, 5])
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gl])
  CALL obj%GetParam(isHomogeneous=isHomogeneous)
  CALL OK(.NOT. isHomogeneous, &
          "Quadrangle_SetQuadratureType: different orders, not homogeneous")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          PRODUCT(QuadratureNumber_Quadrangle(p=2, q=5, quadType1=gl, &
                                              quadType2=gl)), &
          "Quadrangle_SetQuadratureType: count with different orders")
END BLOCK

! Test 2: different numbers of points
BLOCK
  TYPE(QuadratureOpt_) :: obj
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Initiate(isHomogeneous=math%no, nips=[2, 3], &
                    topoType=elemopt%quadrangle, nsd=2, xidim=2)
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gl])
  CALL obj%GetParam(isHomogeneous=isHomogeneous)
  CALL OK(.NOT. isHomogeneous, &
          "Quadrangle_SetQuadratureType: different nips, not homogeneous")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6, &
          "Quadrangle_SetQuadratureType: count with nips 2 and 3")
END BLOCK

END PROGRAM main
