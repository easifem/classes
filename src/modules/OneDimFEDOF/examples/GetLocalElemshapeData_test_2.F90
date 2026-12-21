!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Shape data of the hierarchical element, cells of different order
!
! The four cells have the orders 3, 1, 4 and 2. SetFE gives the element
! the order of the cell. So a cell of order p has p + 1 functions, and
! p + 1 Gauss-Legendre points for the quadrature order 2p.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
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

INTEGER(I4B), PARAMETER :: order(4) = [3, 1, 4, 2]
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: iel

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=4)
CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", islocal=math%yes, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

DO iel = 1, 4
  BLOCK
    CLASS(AbstractOneDimFE_), POINTER :: fe
    TYPE(ElemShapeData_) :: elemsd
    TYPE(QuadraturePoint_) :: quad

    CALL obj%SetFE(globalElement=iel, islocal=math%yes)
    fe => obj%GetFEPointer()
    CALL fe%GetQuadraturePoints(quad=quad)
    CALL fe%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
    CALL OK(elemsd%nns .EQ. order(iel) + 1, &
            "cell "//ToString(iel)//": number of functions")
    CALL OK(elemsd%nips .EQ. order(iel) + 1, &
            "cell "//ToString(iel)//": number of quadrature points")
    fe => NULL()
  END BLOCK
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
