!> author: Shion Shimizu
! date: 2026-12-02
! summary: Create every infinitesimal strain model from its name
!
! Each name gives a model of the right type, in any case. An unknown name
! gives a null pointer and, in debug builds, raises one error.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE MaterialFactory, ONLY: InfinitesimalStrainModelFactory
USE Test_Method, ONLY: OK

IMPLICIT NONE

! an unknown name is an error in debug builds only
#ifdef DEBUG_VER
INTEGER, PARAMETER :: one = 1
#else
INTEGER, PARAMETER :: one = 0
#endif

CHARACTER(17), PARAMETER :: names(8) = ["linearElastic    ", &
                                        "VONMISES         ", &
                                        "j2               ", &
                                        "druckerPrager    ", &
                                        "mohrCoulomb      ", &
                                        "modifiedCamClay  ", &
                                        "OCC              ", &
                                        "linearPoroElastic"]
INTEGER(I4B), PARAMETER :: want(8) = [1, 2, 2, 3, 4, 5, 5, 6]
INTEGER(I4B) :: ii, nerr
CLASS(AbstractInfinitesimalStrainModel_), POINTER :: model

CALL e%SetQuietMode(math%yes)

! Test 1: every name
DO ii = 1, SIZE(names)
  model => InfinitesimalStrainModelFactory(TRIM(names(ii)))
  CALL OK(ModelKind(model) .EQ. want(ii), &
          "InfinitesimalStrainModelFactory: "//TRIM(names(ii)))
  IF (ASSOCIATED(model)) DEALLOCATE (model)
END DO

! Test 2: unknown name
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
model => InfinitesimalStrainModelFactory("sekiguchiOhta")
CALL OK(.NOT. ASSOCIATED(model) .AND. &
        e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + one, &
        "InfinitesimalStrainModelFactory: unknown name")
CALL e%SetStopOnError(math%yes)

CONTAINS

!> 1 linear elastic, 2 von Mises, 3 Drucker-Prager, 4 Mohr-Coulomb,
! 5 Cam clay, 6 linear poroelastic, 0 otherwise or null

FUNCTION ModelKind(model) RESULT(ans)
  CLASS(AbstractInfinitesimalStrainModel_), POINTER, INTENT(IN) :: model
  INTEGER(I4B) :: ans

  ans = 0
  IF (.NOT. ASSOCIATED(model)) RETURN
  SELECT TYPE (model)
  TYPE IS (LinearElasticModel_)
    ans = 1
  TYPE IS (AdditiveVonMisesModel_)
    ans = 2
  TYPE IS (AdditiveDruckerPragerModel_)
    ans = 3
  TYPE IS (AdditiveMohrCoulombModel_)
    ans = 4
  TYPE IS (AdditiveCamClayModel_)
    ans = 5
  TYPE IS (LinearPoroElasticModel_)
    ans = 6
  END SELECT
END FUNCTION ModelKind
END PROGRAM main
