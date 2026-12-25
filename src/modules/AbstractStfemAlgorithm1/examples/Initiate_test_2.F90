!> author: Shion Shimizu
! date: 2026-12-25
! summary: Initiate with an unknown scalingOpt
!
! scalingOpt must be "M", "K" or "I", in upper or lower case. In a debug
! build any other letter raises exactly one error, and `Initiate` leaves
! the object not initiated. This holds for the parent and for the
! children `UStfemAlgorithm1_` and `VStfemAlgorithm1_`, which stop
! after the parent. A blank, which ImportFromToml gives for an empty
! value, is unknown too. A release build does not check the letter: it
! raises no error. A valid letter after the error initiates the object
! again.

PROGRAM main
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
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
USE UStfemAlgorithm1_Class, ONLY: UStfemAlgorithm1_
USE VStfemAlgorithm1_Class, ONLY: VStfemAlgorithm1_
IMPLICIT NONE

#ifdef DEBUG_VER
LOGICAL(LGT), PARAMETER :: isDebug = .TRUE.
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
LOGICAL(LGT), PARAMETER :: isDebug = .FALSE.
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
CHARACTER(6), PARAMETER :: names(3) = ["parent", "U     ", "V     "]
CHARACTER(1), PARAMETER :: bad(2) = ["X", " "]
CHARACTER(1), PARAMETER :: letters(3) = ["m", "k", "i"]
CLASS(AbstractStfemAlgorithm1_), ALLOCATABLE :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: nerr, ic, ii
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)

DO ic = 1, SIZE(names)
  IF (ALLOCATED(obj)) DEALLOCATE (obj)
  SELECT CASE (ic)
  CASE (1)
    ALLOCATE (AbstractStfemAlgorithm1_ :: obj)
  CASE (2)
    ALLOCATE (UStfemAlgorithm1_ :: obj)
  CASE DEFAULT
    ALLOCATE (VStfemAlgorithm1_ :: obj)
  END SELECT

  ! Test 1: an unknown letter and a blank
  DO ii = 1, SIZE(bad)
    label = TRIM(names(ic))//', "'//bad(ii)//'"'
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt=bad(ii))
    nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
    CALL OK(nerr .EQ. expectedErrors, label//": one error in debug")
    CALL OK((.NOT. obj%IsInitiated()) .OR. (.NOT. isDebug), &
            label//": not initiated in debug")
  END DO

  ! Test 2: the valid letters in lower case give no error
  DO ii = 1, SIZE(letters)
    label = TRIM(names(ic))//', "'//letters(ii)//'"'
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt=letters(ii))
    nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
    CALL OK(nerr .EQ. 0 .AND. obj%IsInitiated(), &
            label//": no error, initiated")
  END DO
END DO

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
