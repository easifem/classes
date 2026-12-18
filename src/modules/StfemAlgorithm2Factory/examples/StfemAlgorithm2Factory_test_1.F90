!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: StfemAlgorithm2Factory by name and by toml table
!
! StfemAlgorithm2Factory returns a pointer to a new child of
! AbstractStfemAlgorithm2_.
!
!- Called with a name, it reads the first three characters of the
!  name, case ignored: "UST" gives UStfemAlgorithm2_, "VST" gives
!  VStfemAlgorithm2_. For any other name the result is not associated,
!  with an error in a debug build.
!- Called with a toml table, it reads the key "name" of the table.
!  If the key is missing it uses "UStfemAlgorithm2".
!
! The caller owns the returned pointer and deallocates it.
!
! The toml file StfemAlgorithm2Factory_test_1.toml has three tables:
!
!```toml
![ustfem]
!name = "UStfemAlgorithm2"
!scalingOpt = "K"
!
![vstfem]
!name = "VStfemAlgorithm2"
!scalingOpt = "I"
!
![noname]
!scalingOpt = "M"
!```

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE StfemAlgorithm2FactoryUtility, ONLY: StfemAlgorithm2Factory
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE UStfemAlgorithm2_Class, ONLY: UStfemAlgorithm2_
USE VStfemAlgorithm2_Class, ONLY: VStfemAlgorithm2_
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CHARACTER(*), PARAMETER :: filename = "StfemAlgorithm2Factory_test_1.toml"
CLASS(AbstractStfemAlgorithm2_), POINTER :: obj
TYPE(toml_table), ALLOCATABLE :: table

CALL e%SetQuietMode(math%yes)

obj => NULL()
CALL GetValue(table=table, filename=filename)

! Test 1: by name, UStfemAlgorithm2 gives UStfemAlgorithm2_
BLOCK
  obj => StfemAlgorithm2Factory(name="UStfemAlgorithm2")
  CALL OK(ASSOCIATED(obj), "name UStfemAlgorithm2: associated")
  CALL OK(IsUStfem(obj), "name UStfemAlgorithm2: UStfemAlgorithm2_")
  CALL OK(.NOT. obj%IsInitiated(), "name UStfemAlgorithm2: not initiated")
  CALL FreeObj(obj)
END BLOCK

! Test 2: by name, VStfemAlgorithm2 gives VStfemAlgorithm2_
BLOCK
  obj => StfemAlgorithm2Factory(name="VStfemAlgorithm2")
  CALL OK(IsVStfem(obj), "name VStfemAlgorithm2: VStfemAlgorithm2_")
  CALL FreeObj(obj)
END BLOCK

! Test 3: by name, only the first three characters count, case ignored
BLOCK
  obj => StfemAlgorithm2Factory(name="ust")
  CALL OK(IsUStfem(obj), "name ust: UStfemAlgorithm2_")
  CALL FreeObj(obj)

  obj => StfemAlgorithm2Factory(name="vStFEM")
  CALL OK(IsVStfem(obj), "name vStFEM: VStfemAlgorithm2_")
  CALL FreeObj(obj)
END BLOCK

! Test 4: by name, an unknown name gives no object
BLOCK
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj => StfemAlgorithm2Factory(name="TDGAlgorithm")
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "name TDGAlgorithm: one error in debug")
  CALL OK(.NOT. ASSOCIATED(obj), "name TDGAlgorithm: not associated")
  CALL e%SetStopOnError(math%yes)
END BLOCK

! Test 5: by toml table, name = "UStfemAlgorithm2"
BLOCK
  obj => FromTable("ustfem")
  CALL OK(IsUStfem(obj), "table ustfem: UStfemAlgorithm2_")

  ! the same table then sets the options of the object
  CALL obj%ImportFromToml(tomlName="ustfem", filename=filename)
  CALL OK(obj%scalingOpt .EQ. "K", "table ustfem: scalingOpt = K")
  CALL FreeObj(obj)
END BLOCK

! Test 6: by toml table, name = "VStfemAlgorithm2"
BLOCK
  obj => FromTable("vstfem")
  CALL OK(IsVStfem(obj), "table vstfem: VStfemAlgorithm2_")
  CALL FreeObj(obj)
END BLOCK

! Test 7: by toml table without name, default UStfemAlgorithm2_
BLOCK
  obj => FromTable("noname")
  CALL OK(IsUStfem(obj), "table noname: UStfemAlgorithm2_")
  CALL FreeObj(obj)
END BLOCK

DEALLOCATE (table)

CONTAINS

! Calls the factory with the sub-table tomlName of table
FUNCTION FromTable(tomlName) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: tomlName
  CLASS(AbstractStfemAlgorithm2_), POINTER :: ans

  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat

  node => NULL()
  CALL toml_get(table, tomlName, node, origin=origin, &
                requested=math%no, stat=stat)
  CALL OK(ASSOCIATED(node), "table "//tomlName//": found in toml file")
  ans => StfemAlgorithm2Factory(node)
  node => NULL()
END FUNCTION FromTable

! True if the dynamic type of algo is UStfemAlgorithm2_
FUNCTION IsUStfem(algo) RESULT(ans)
  CLASS(AbstractStfemAlgorithm2_), INTENT(IN) :: algo
  LOGICAL(LGT) :: ans

  SELECT TYPE (algo)
  TYPE IS (UStfemAlgorithm2_)
    ans = .TRUE.
  CLASS DEFAULT
    ans = .FALSE.
  END SELECT
END FUNCTION IsUStfem

! True if the dynamic type of algo is VStfemAlgorithm2_
FUNCTION IsVStfem(algo) RESULT(ans)
  CLASS(AbstractStfemAlgorithm2_), INTENT(IN) :: algo
  LOGICAL(LGT) :: ans

  SELECT TYPE (algo)
  TYPE IS (VStfemAlgorithm2_)
    ans = .TRUE.
  CLASS DEFAULT
    ans = .FALSE.
  END SELECT
END FUNCTION IsVStfem

! Deallocates the object made by the factory
SUBROUTINE FreeObj(algo)
  CLASS(AbstractStfemAlgorithm2_), POINTER, INTENT(INOUT) :: algo

  CALL algo%DEALLOCATE()
  DEALLOCATE (algo)
  algo => NULL()
END SUBROUTINE FreeObj

END PROGRAM main
