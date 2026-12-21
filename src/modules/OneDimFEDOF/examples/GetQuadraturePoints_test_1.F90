!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Quadrature points of the element, orders 1 to 4
!
! SetFE sets the quadrature order of a cell to its order p times
! scaleForQuadOrder, which is 2 by default. The Gauss-Legendre rule of
! order 2p has p + 1 points, and the weights add up to 2, the length of
! the reference line.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeQuadratureOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

DO order = 1, 4
  BLOCK
    CLASS(AbstractOneDimFE_), POINTER :: fe
    TYPE(QuadraturePoint_) :: quad

    CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                      baseInterpolation="Hierarchical", &
                      quadratureType=TypeQuadratureOpt%gaussLegendre)
    CALL obj%SetFE(globalElement=1, islocal=math%yes)
    fe => obj%GetFEPointer()
    CALL fe%GetQuadraturePoints(quad=quad)
    CALL OK(SIZE(quad%points, 2) .EQ. order + 1, &
            "order "//ToString(order)//": number of points")
    CALL OK(ABS(SUM(quad%points(quad%txi + 1, :)) - 2.0_DFP) .LT. tol, &
            "order "//ToString(order)//": weights add up to 2")
    fe => NULL()
  END BLOCK
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
