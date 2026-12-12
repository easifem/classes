!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing EngineFactory with the NATIVE_SERIAL engine

PROGRAM main
USE AbstractEngine_Class, ONLY: AbstractEngine_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineFactoryUtility, ONLY: EngineFactory
USE EngineOpt_Class, ONLY: TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE NativeSerialEngine_Class, ONLY: NativeSerialEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(AbstractEngine_), POINTER :: engine

CALL e%SetQuietMode(math%yes)

! Test 1: NATIVE_SERIAL gives a NativeSerialEngine_
BLOCK
  LOGICAL :: isok

  engine => EngineFactory(TypeEngineOpt%native_serial)
  CALL OK(ASSOCIATED(engine), "EngineFactory: NATIVE_SERIAL associated")

  isok = .FALSE.
  SELECT TYPE (engine)
  TYPE IS (NativeSerialEngine_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "EngineFactory: NATIVE_SERIAL type")

  CALL engine%Initiate()
  CALL engine%DEALLOCATE()
  DEALLOCATE (engine)
END BLOCK

! Test 2: the name is not case sensitive, trailing blanks are ignored
BLOCK
  LOGICAL :: isok

  engine => EngineFactory("native_serial  ")

  isok = .FALSE.
  SELECT TYPE (engine)
  TYPE IS (NativeSerialEngine_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "EngineFactory: lower case native_serial")

  DEALLOCATE (engine)
END BLOCK

END PROGRAM main
