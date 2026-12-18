!> author: Shion Shimizu
! date: 2026-12-18
! summary: Initiate of UStfemAlgorithm2_ with an unknown scalingOpt
!
! scalingOpt must be "M", "K" or "I", in upper or lower case. In a debug
! build any other letter raises exactly one error, and Initiate leaves
! the object not initiated. A blank, which ImportFromToml gives for an
! empty value, is unknown too. A release build does not check the
! letter, as the classes convention says: it raises no error. A valid
! letter after the error initiates the object again.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
USE UStfemAlgorithm2_Class, ONLY: UStfemAlgorithm2_
IMPLICIT NONE

#ifdef DEBUG_VER
LOGICAL(LGT), PARAMETER :: isDebug = .TRUE.
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
LOGICAL(LGT), PARAMETER :: isDebug = .FALSE.
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
TYPE(UStfemAlgorithm2_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)

! Test 1: an unknown letter
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, scalingOpt="X")
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "X: one error in debug")
  CALL OK((.NOT. obj%IsInitiated()) .OR. (.NOT. isDebug), &
          "X: not initiated in debug")
END BLOCK

! Test 2: a blank
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, scalingOpt=" ")
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "blank: one error in debug")
  CALL OK((.NOT. obj%IsInitiated()) .OR. (.NOT. isDebug), &
          "blank: not initiated in debug")
END BLOCK

! Test 3: the valid letters in lower case give no error
BLOCK
  CHARACTER(1), PARAMETER :: letters(3) = ["m", "k", "i"]
  INTEGER(I4B) :: ii

  DO ii = 1, SIZE(letters)
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt=letters(ii))
    nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
    CALL OK(nerr .EQ. 0 .AND. obj%IsInitiated(), &
            letters(ii)//": no error, initiated")
  END DO
END BLOCK

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

CONTAINS

! Shape data of a Lagrange time element on times and of its facets
SUBROUTINE GetTimeShapeData(order, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(OneDimLagrangeFE_) :: fe
  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
  CALL fe%DEALLOCATE()
END SUBROUTINE GetTimeShapeData

END PROGRAM main
