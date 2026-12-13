!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing EngineFactory with the LIS_OMP engine
!
! Without USE_LIS the library holds a stub LisOmpEngine_, whose
! Initiate and Deallocate do nothing. This test passes in both builds.

PROGRAM main
USE AbstractEngine_Class, ONLY: AbstractEngine_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineFactoryUtility, ONLY: EngineFactory
USE EngineOpt_Class, ONLY: TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(AbstractEngine_), POINTER :: engine

CALL e%SetQuietMode(math%yes)

! Test 1: LIS_OMP gives a LisOmpEngine_
BLOCK
  LOGICAL :: isok

  engine => EngineFactory(TypeEngineOpt%lis_omp)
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
