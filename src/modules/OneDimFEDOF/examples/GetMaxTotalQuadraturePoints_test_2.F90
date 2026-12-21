!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: GetMaxTotalQuadraturePoints for cells of different order
!
! The cell of the highest order decides, wherever it is in the mesh. A
! cell of order p has p + 1 Gauss-Legendre points.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=3)

CALL obj%Initiate(order=[4, 2, 1], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", islocal=math%yes, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)
CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 5, "highest order first")

CALL obj%Initiate(order=[1, 3, 2], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", islocal=math%yes, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)
CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 4, "highest order inside")

CALL obj%Initiate(order=[1, 2, 5], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", islocal=math%yes, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)
CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 6, "highest order last")

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
