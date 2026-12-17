!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Get the quadrature points of a tetrahedron by number of points
!
! With nips set, Tetrahedron_GetQuadraturePoints takes the Solin rule
! with that many points. Here nips is the size of the rule of order 5, so
! the result is the same as with order = 5.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: QuadratureNumber_Tetrahedron
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadratureOpt_) :: obj
TYPE(QuadraturePoint_) :: byOrder, byNips
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

n = QuadratureNumber_Tetrahedron(order=5, quadType=ipopt%GaussLegendre)

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], order=[5], &
                  topoType=elemopt%tetrahedron, nsd=3, xidim=3, &
                  refelemDomain="U")
CALL obj%Tetrahedron_GetQuadraturePoints(quad=byOrder)
CALL obj%DEALLOCATE()

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], nips=[n], &
                  topoType=elemopt%tetrahedron, nsd=3, xidim=3, &
                  refelemDomain="U")
CALL obj%Tetrahedron_GetQuadraturePoints(quad=byNips)

CALL OK(SIZE(byNips%points, 2) .EQ. n, "Tetrahedron nips: count")
CALL OK(ALL(SHAPE(byNips%points) .EQ. SHAPE(byOrder%points)), &
        "Tetrahedron nips: same shape as by order")
CALL OK(ALL(ABS(byNips%points - byOrder%points) .LT. tol), &
        "Tetrahedron nips: same rule as by order")

CALL obj%DEALLOCATE()
END PROGRAM main
