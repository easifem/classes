!> author: Shion Shimizu
! date: 2026-12-26
! summary: SDAlgorithm2Factory for SequentialSolveSDAlgorithm2_
!
!- Test 1: the names of the Bathe variants, of the Runge-Kutta presets
!  and ButcherTableau give a SequentialSolveSDAlgorithm2_ without a
!  method.
!- Test 2: the toml tables with methodName Bathe and ButcherTableau
!  give a SequentialSolveSDAlgorithm2_. ImportFromToml then reads the
!  same table.

PROGRAM main
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SDAlgorithm2FactoryUtility, ONLY: SDAlgorithm2Factory
USE SequentialSolveSDAlgorithm2_Class, ONLY: SequentialSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SDAlgorithm2Factory_test_3.toml"
CHARACTER(16), PARAMETER :: names(10) = [CHARACTER(16) :: "Bathe", &
                                         "gammaBathe", "RhoBathe", &
                                         "BetaBathe", "SDIRK2", "sdirk3", &
                                         "TRBDF2", "RK4", "rk4", &
                                         "ButcherTableau"]
CLASS(AbstractSingleStepSDAlgorithm2_), POINTER :: obj
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: ii

obj => NULL()

! Test 1: by name
DO ii = 1, SIZE(names)
  obj => SDAlgorithm2Factory(name=TRIM(names(ii)))
  CALL OK(IsSequentialSolve(obj), "name "//TRIM(names(ii))// &
          ": SequentialSolveSDAlgorithm2_")
  IF (ASSOCIATED(obj)) THEN
    CALL OK(LEN_TRIM(obj%name) .EQ. 0 .AND. .NOT. obj%IsInitiated(), &
            "name "//TRIM(names(ii))//": no method, not initiated")
  END IF
  CALL FreeObj(obj)
END DO

CALL GetValue(table=table, filename=filename)

! Test 2: by toml table
obj => FromTable("bathe")
CALL OK(IsSequentialSolve(obj), "table bathe: SequentialSolveSDAlgorithm2_")
CALL obj%ImportFromToml(tomlName="bathe", filename=filename)
CALL OK(TRIM(obj%name) .EQ. "BATH" .AND. obj%IsInitiated(), &
        "table bathe: Bathe, initiated")
CALL FreeObj(obj)

obj => FromTable("tableau")
CALL OK(IsSequentialSolve(obj), &
        "table tableau: SequentialSolveSDAlgorithm2_")
CALL FreeObj(obj)

DEALLOCATE (table)

CONTAINS

! Calls the factory with the sub-table tomlName of table
FUNCTION FromTable(tomlName) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: tomlName
  CLASS(AbstractSingleStepSDAlgorithm2_), POINTER :: ans

  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat

  node => NULL()
  CALL toml_get(table, tomlName, node, origin=origin, &
                requested=math%no, stat=stat)
  CALL OK(ASSOCIATED(node), "table "//tomlName//": found in toml file")
  ans => SDAlgorithm2Factory(node)
  node => NULL()
END FUNCTION FromTable

! True if the dynamic type of algo is SequentialSolveSDAlgorithm2_
FUNCTION IsSequentialSolve(algo) RESULT(ans)
  CLASS(AbstractSingleStepSDAlgorithm2_), POINTER, INTENT(IN) :: algo
  LOGICAL(LGT) :: ans

  ans = .FALSE.
  IF (.NOT. ASSOCIATED(algo)) RETURN
  SELECT TYPE (algo)
  TYPE IS (SequentialSolveSDAlgorithm2_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsSequentialSolve

! Deallocates the object made by the factory
SUBROUTINE FreeObj(algo)
  CLASS(AbstractSingleStepSDAlgorithm2_), POINTER, INTENT(INOUT) :: algo

  IF (.NOT. ASSOCIATED(algo)) RETURN
  CALL algo%DEALLOCATE()
  DEALLOCATE (algo)
  algo => NULL()
END SUBROUTINE FreeObj

END PROGRAM main
