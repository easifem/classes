!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Shape data of the Lagrange element on the cells of a mesh
!
! The four cells of the domain [0, 2] have the orders 2, 3, 1 and 4. The
! test loops over the cells and integrates the constant 1 and the
! function x**2. The sums must be 2 and 8/3.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
REAL(DFP) :: length, second
INTEGER(I4B) :: iel

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)
CALL obj%Initiate(order=[2, 3, 1, 4], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", islocal=math%yes, &
                  ipType=TypeInterpolationOpt%equidistance)

length = 0.0_DFP
second = 0.0_DFP
DO iel = 1, 4
  BLOCK
    CLASS(AbstractOneDimFE_), POINTER :: fe
    TYPE(ElemShapeData_) :: elemsd, geoElemsd
    TYPE(QuadraturePoint_) :: quad
    REAL(DFP) :: xij(1, 2), x
    INTEGER(I4B) :: ips

    xij(1, :) = [h * REAL(iel - 1, DFP), h * REAL(iel, DFP)]
    CALL obj%SetFE(globalElement=iel, islocal=math%yes)
    fe => obj%GetFEPointer()
    CALL fe%GetGlobalElemShapeData2(elemsd=elemsd, xij=xij, &
                                    geoelemsd=geoElemsd, quad=quad)
    DO ips = 1, elemsd%nips
      x = DOT_PRODUCT(xij(1, 1:2), geoElemsd%N(1:2, ips))
      length = length + elemsd%ws(ips) * elemsd%js(ips)
      second = second + elemsd%ws(ips) * elemsd%js(ips) * x**2
    END DO
    fe => NULL()
  END BLOCK
END DO

CALL OK(ABS(length - 2.0_DFP) .LT. tol, "integral of 1")
CALL OK(ABS(second - 8.0_DFP / 3.0_DFP) .LT. tol, "integral of x**2")

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
