!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: A second Initiate computes the maximum values again
!
! The object stores the maximum size of the connectivity and the maximum
! number of quadrature points. Deallocate resets them, so a second
! Initiate with another order gives the new values.

PROGRAM main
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
                  scaleForQuadOrder=3_I4B)
CALL OK(obj%GetMaxTotalConnectivity() .EQ. 3, "order 2: connectivity")
CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 4, "order 2: points")

CALL obj%Initiate(order=3_I4B, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)
CALL OK(obj%GetMaxTotalConnectivity() .EQ. 4, "order 3: connectivity")
CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 4, "order 3: points")

CALL obj%Initiate(order=1_I4B, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)
CALL OK(obj%GetMaxTotalConnectivity() .EQ. 2, "order 1: connectivity")
CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 2, "order 1: points")

CALL obj%DEALLOCATE()
CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", &
        "Deallocate: default interpolation")
CALL OK(obj%GetTotalDOF() .EQ. 0, "Deallocate: no DOF")
CALL dom%DEALLOCATE()
END PROGRAM main
