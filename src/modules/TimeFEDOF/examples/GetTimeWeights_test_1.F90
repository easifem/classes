!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Time DOFs of a function in a Lagrange and a hierarchical basis
!
! GetTimeWeights returns the sample times and the weights, so that
! DOF(a) = sum_b weights(a, b) * f(sampleTimes(b)).
!
! - Lagrange, order 2: the DOFs are the values at `times`.
! - Hierarchical, order 3: the function f(t) = 1 + 2 t - t**2 + t**3 is in
!   the space, so sum_a N_a(t) DOF(a) = f(t) at every time.
! - Without `times`, the result is f(0), constant in time.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: ends(2) = [0.5_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: points(3) = [0.5_DFP, 1.25_DFP, 2.0_DFP]
TYPE(TimeFEDOF_) :: obj
CLASS(AbstractOneDimFE_), POINTER :: fe
TYPE(ElemShapeData_) :: elemsd, geoElemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP), ALLOCATABLE :: sampleTimes(:), weights(:, :), dofs(:)
INTEGER(I4B) :: ii
LOGICAL :: isok
#ifdef DEBUG_VER
INTEGER(I4B) :: nerr
#endif

CALL e%SetQuietMode(math%yes)

! Test 1: Lagrange, order 2
CALL obj%Initiate(order=2, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  ipType=TypeQuadratureOpt%equidistance, &
                  quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights, &
                        times=points)
dofs = MATMUL(weights, f(sampleTimes))
CALL OK(SIZE(dofs) .EQ. 3 .AND. SIZE(sampleTimes) .EQ. 3, "Lagrange: sizes")
CALL OK(ALL(ABS(dofs - f(points)) .LT. tol), "Lagrange: values at times")

CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights)
dofs = MATMUL(weights, f(sampleTimes))
CALL OK(SIZE(dofs) .EQ. 3 .AND. ALL(ABS(dofs - 1.0_DFP) .LT. tol), &
        "Lagrange without times: f(0)")

! Test 2: hierarchical, order 3. The points inside the element are not the
! quadrature points of the projection.
CALL obj%Initiate(order=3, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", &
                  quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights, &
                        times=ends)
dofs = MATMUL(weights, f(sampleTimes))
CALL OK(SIZE(dofs) .EQ. 4, "hierarchical: size")
CALL OK(ALL(ABS(dofs(1:2) - f(ends)) .LT. tol), "hierarchical: end values")

fe => obj%GetFEPointer()
CALL fe%GetQuadraturePoints(quad)
quad%points(1, :) = 0.8_DFP * quad%points(1, :) + 0.05_DFP
CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=ends, &
                                   geoElemsd=geoElemsd, quad=quad, &
                                   doNotInitQuad=math%yes)
isok = elemsd%nips .GE. 4
DO ii = 1, elemsd%nips
  isok = isok .AND. ABS(DOT_PRODUCT(dofs, elemsd%N(1:4, ii)) &
                        - f(elemsd%coord(1, ii))) .LT. tol
END DO
CALL OK(isok, "hierarchical: values inside the element")

CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights)
dofs = MATMUL(weights, f(sampleTimes))
CALL OK(ALL(ABS(dofs - [1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
        "hierarchical without times: f(0)")

! Test 3: hierarchical, order 1 needs the two ends only
CALL obj%Initiate(order=1, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", &
                  quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights, &
                        times=ends)
dofs = MATMUL(weights, f(sampleTimes))
CALL OK(SIZE(sampleTimes) .EQ. 2, "order 1: two sample times")
CALL OK(ALL(ABS(dofs - f(ends)) .LT. tol), "order 1: end values")

#ifdef DEBUG_VER
! Test 4: errors
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights, &
                        times=points)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "size of times: error")
CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights, &
                        times=[1.0_DFP, 1.0_DFP])
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 2, "repeated time: error")
CALL obj%Initiate(order=1, baseContinuity="H1", &
                  baseInterpolation="Orthogonal", &
                  quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL obj%GetTimeWeights(sampleTimes=sampleTimes, weights=weights, &
                        times=ends)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 3, "orthogonal: error")
CALL e%SetStopOnError(math%yes)
#endif

CALL obj%DEALLOCATE()
IF (ALLOCATED(sampleTimes)) DEALLOCATE (sampleTimes)
IF (ALLOCATED(weights)) DEALLOCATE (weights)
IF (ALLOCATED(dofs)) DEALLOCATE (dofs)

CONTAINS

ELEMENTAL FUNCTION f(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  REAL(DFP) :: ans
  ans = 1.0_DFP + 2.0_DFP * t - t**2 + t**3
END FUNCTION f

END PROGRAM main
