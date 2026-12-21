!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Quadrature points of cells of different order, scale 3
!
! With scaleForQuadOrder = 3 a cell of order p has the quadrature order
! 3p. The Gauss-Legendre rule of order n has INT(n / 2) + 1 points.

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

INTEGER(I4B), PARAMETER :: order(3) = [2, 4, 1]
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: iel

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=3)
CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", islocal=math%yes, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre, &
                  scaleForQuadOrder=3)

DO iel = 1, 3
  BLOCK
    CLASS(AbstractOneDimFE_), POINTER :: fe
    TYPE(QuadraturePoint_) :: quad

    CALL obj%SetFE(globalElement=iel, islocal=math%yes)
    fe => obj%GetFEPointer()
    CALL fe%GetQuadraturePoints(quad=quad)
    CALL OK(fe%GetQuadratureOrder() .EQ. 3 * order(iel), &
            "cell "//ToString(iel)//": quadrature order")
    CALL OK(SIZE(quad%points, 2) .EQ. 3 * order(iel) / 2 + 1, &
            "cell "//ToString(iel)//": number of points")
    fe => NULL()
  END BLOCK
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
