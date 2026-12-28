!> author: Shion Shimizu
! date: 2026-12-26
! summary: SDAlgorithm2Factory by name and by toml table
!
! SDAlgorithm2Factory returns a pointer to a new child of
! AbstractSingleStepSDAlgorithm2_. It chooses no method.
!
!- Called with a name, it reads the first four characters of the name,
!  case ignored. The methods of SingleSolveSDAlgorithm2_ give an
!  object of this type.
!- Called with a toml table, it reads the key "methodName" of the
!  table, the key that ImportFromToml reads. If the key is missing it
!  uses "NEWM".
!
! The caller owns the returned pointer and deallocates it.

PROGRAM main
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SDAlgorithm2FactoryUtility, ONLY: SDAlgorithm2Factory
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SDAlgorithm2Factory_test_1.toml"
CHARACTER(16), PARAMETER :: names(8) = [CHARACTER(16) :: "Newmark", &
                                        "Trapezoidal", "HHTAlpha", "GENA", &
                                        "generalizedAlpha", "Collocation", &
                                        "Houbolt", "newm"]
CLASS(AbstractSingleStepSDAlgorithm2_), POINTER :: obj
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: ii

obj => NULL()

! Test 1: by name, every method of SingleSolveSDAlgorithm2_
DO ii = 1, SIZE(names)
  obj => SDAlgorithm2Factory(name=TRIM(names(ii)))
  CALL OK(IsSingleSolve(obj), "name "//TRIM(names(ii))// &
          ": SingleSolveSDAlgorithm2_")
  CALL OK(LEN_TRIM(obj%name) .EQ. 0 .AND. .NOT. obj%IsInitiated(), &
          "name "//TRIM(names(ii))//": no method, not initiated")
  CALL FreeObj(obj)
END DO

CALL GetValue(table=table, filename=filename)

! Test 2: by toml table; the same table then chooses the method
obj => FromTable("gena")
CALL OK(IsSingleSolve(obj), "table gena: SingleSolveSDAlgorithm2_")
CALL obj%ImportFromToml(tomlName="gena", filename=filename)
CALL OK(TRIM(obj%name) .EQ. "GENA" .AND. obj%IsInitiated(), &
        "table gena: generalized-alpha, initiated")
CALL FreeObj(obj)

obj => FromTable("houbolt")
CALL OK(IsSingleSolve(obj), "table houbolt: SingleSolveSDAlgorithm2_")
CALL FreeObj(obj)

! Test 3: by toml table without methodName, default NEWM
obj => FromTable("noname")
CALL OK(IsSingleSolve(obj), "table noname: SingleSolveSDAlgorithm2_")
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

! True if the dynamic type of algo is SingleSolveSDAlgorithm2_
FUNCTION IsSingleSolve(algo) RESULT(ans)
  CLASS(AbstractSingleStepSDAlgorithm2_), POINTER, INTENT(IN) :: algo
  LOGICAL(LGT) :: ans

  ans = .FALSE.
  IF (.NOT. ASSOCIATED(algo)) RETURN
  SELECT TYPE (algo)
  TYPE IS (SingleSolveSDAlgorithm2_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsSingleSolve

! Deallocates the object made by the factory
SUBROUTINE FreeObj(algo)
  CLASS(AbstractSingleStepSDAlgorithm2_), POINTER, INTENT(INOUT) :: algo

  IF (.NOT. ASSOCIATED(algo)) RETURN
  CALL algo%DEALLOCATE()
  DEALLOCATE (algo)
  algo => NULL()
END SUBROUTINE FreeObj

END PROGRAM main
