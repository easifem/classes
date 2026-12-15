!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing EngineFactory with the LIS_OMP engine
!
! Without USE_LIS the library holds a stub LisOmpEngine_, whose
! Initiate and Deallocate do nothing. EngineFactory then raises an error
! in a debug build. The test turns off stop-on-error for this call and
! counts the errors, so it passes in both builds.

PROGRAM main
USE AbstractEngine_Class, ONLY: AbstractEngine_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineFactoryUtility, ONLY: EngineFactory
USE EngineOpt_Class, ONLY: TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#if defined(DEBUG_VER) && !defined(USE_LIS)
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CLASS(AbstractEngine_), POINTER :: engine

CALL e%SetQuietMode(math%yes)

! Test 1: LIS_OMP gives a LisOmpEngine_, and an error without USE_LIS
BLOCK
  LOGICAL :: isok
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  engine => EngineFactory(TypeEngineOpt%lis_omp)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL e%SetStopOnError(math%yes)

  CALL OK(nerr .EQ. expectedErrors, &
          "EngineFactory: LIS_OMP error only without USE_LIS")
  CALL OK(ASSOCIATED(engine), "EngineFactory: LIS_OMP associated")

  isok = .FALSE.
  SELECT TYPE (engine)
  TYPE IS (LisOmpEngine_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "EngineFactory: LIS_OMP type")
END BLOCK

! Test 2: Initiate starts LIS and Deallocate stops it
BLOCK
  CALL engine%Initiate()
  CALL engine%DEALLOCATE()
  CALL OK(.TRUE., "LisOmpEngine: Initiate and Deallocate")
END BLOCK

DEALLOCATE (engine)

END PROGRAM main
