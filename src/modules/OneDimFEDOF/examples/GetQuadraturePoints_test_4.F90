!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: quadratureOrder and quadratureNips have no effect
!
! The quadrature order of a cell is always its order times
! scaleForQuadOrder. An explicit order or number of points in Initiate
! does not change it. The cell has order 2, so the Gauss-Legendre rule
! has 3 points.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

CALL obj%Initiate(order=2_I4B, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", &
                  quadratureType=TypeQuadratureOpt%gaussLegendre, &
                  quadratureOrder=9_I4B)
CALL Check("quadratureOrder")

CALL obj%Initiate(order=2_I4B, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", &
                  quadratureType=TypeQuadratureOpt%gaussLegendre, &
                  quadratureNips=7_I4B)
CALL Check("quadratureNips")

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE Check(msg)
  CHARACTER(*), INTENT(IN) :: msg
  CLASS(AbstractOneDimFE_), POINTER :: fe

  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 3, &
          msg//": GetMaxTotalQuadraturePoints")
  CALL obj%SetFE(globalElement=1, islocal=math%yes)
  fe => obj%GetFEPointer()
  CALL OK(fe%GetQuadratureOrder() .EQ. 4, msg//": quadrature order")
  CALL OK(fe%GetTotalQuadraturePoints() .EQ. 3, msg//": points")
  fe => NULL()
END SUBROUTINE Check
END PROGRAM main
