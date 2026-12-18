!> author: Shion Shimizu
! date: 2026-12-02
! summary: Create a solid mechanics model from its name
!
! The names of the infinitesimal strain models work. An unknown name
! gives a null pointer, not a default model, and in debug builds raises
! one error.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MaterialFactory, ONLY: SolidMechanicsModelFactory
USE Test_Method, ONLY: OK

IMPLICIT NONE

! an unknown name is an error in debug builds only
#ifdef DEBUG_VER
INTEGER, PARAMETER :: one = 1
#else
INTEGER, PARAMETER :: one = 0
#endif

CLASS(AbstractSolidMechanicsModel_), POINTER :: model
LOGICAL(LGT) :: isok
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

! Test 1: a model of the infinitesimal strain family
model => SolidMechanicsModelFactory("mohrCoulomb")
isok = .FALSE.
IF (ASSOCIATED(model)) THEN
  SELECT TYPE (model)
  TYPE IS (AdditiveMohrCoulombModel_)
    isok = .TRUE.
  END SELECT
  DEALLOCATE (model)
END IF
CALL OK(isok, "SolidMechanicsModelFactory: mohrCoulomb")

! Test 2: unknown name
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
model => SolidMechanicsModelFactory("unknownModel")
CALL OK(.NOT. ASSOCIATED(model) .AND. &
        e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + one, &
        "SolidMechanicsModelFactory: unknown name")
CALL e%SetStopOnError(math%yes)
END PROGRAM main
