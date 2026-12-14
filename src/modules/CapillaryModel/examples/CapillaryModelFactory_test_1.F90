!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Create capillary models by name
!
! CapillaryModelFactory allocates a model from its name. The name is not
! case sensitive.
!
! The tests check that:
!
! - "VanGenuchtenMualem" gives a VanGenuchtenMualemModel_,
! - "gardner" gives a GardnerModel_,
! - the polymorphic pointer can import its parameters from toml
!   (table [gardner] of ImportFromToml_test_1.toml).

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE BaseType, ONLY: math => TypeMathOpt
USE CapillaryFactory, ONLY: CapillaryModelFactory
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
CLASS(AbstractCapillaryModel_), POINTER :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: van Genuchten-Mualem model
BLOCK
  LOGICAL(LGT) :: isok
  obj => CapillaryModelFactory("VanGenuchtenMualem")
  isok = ASSOCIATED(obj)
  IF (isok) THEN
    SELECT TYPE (obj)
    TYPE IS (VanGenuchtenMualemModel_)
    CLASS DEFAULT
      isok = .FALSE.
    END SELECT
  END IF
  CALL OK(isok, "VanGenuchtenMualem: VanGenuchtenMualemModel_")
  IF (ASSOCIATED(obj)) DEALLOCATE (obj)
END BLOCK

! Test 2: Gardner model, lower-case name
BLOCK
  LOGICAL(LGT) :: isok
  obj => CapillaryModelFactory("gardner")
  isok = ASSOCIATED(obj)
  IF (isok) THEN
    SELECT TYPE (obj)
    TYPE IS (GardnerModel_)
    CLASS DEFAULT
      isok = .FALSE.
    END SELECT
  END IF
  CALL OK(isok, "gardner: GardnerModel_")
END BLOCK

! Test 3: the created model imports its parameters
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, "gardner", node)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%GetTotalParameters() .EQ. 4, &
          "gardner: ImportFromToml through the pointer")
  node => NULL()
  DEALLOCATE (table)
END BLOCK

IF (ASSOCIATED(obj)) DEALLOCATE (obj)
END PROGRAM main
