!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import capillary models from a toml table
!
! The input is ImportFromToml_test_1.toml. The table [gardner] holds the
! four parameters of the Gardner model and [vgm] the five parameters of
! the van Genuchten-Mualem model.
!
! The tests check that ImportFromToml (table version) sets:
!
! - the model name,
! - the number of parameters (GetTotalParameters),
! - the parameter values in the documented order (GetParameters),
! - parameters that GetValue can use.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: Gardner model
BLOCK
  TYPE(GardnerModel_) :: obj
  REAL(DFP) :: params(10), sw, krw
  INTEGER(I4B) :: tsize

  node => NULL()
  CALL toml_get(table, "gardner", node)
  CALL obj%ImportFromToml(table=node)

  CALL OK(TRIM(obj%name) .EQ. "Gardner", "Gardner: name")
  CALL OK(obj%GetTotalParameters() .EQ. 4, "Gardner: GetTotalParameters")

  CALL obj%GetParameters(ans=params, tsize=tsize)
  CALL OK(tsize .EQ. 4, "Gardner: GetParameters tsize")
  CALL OK(ALL(ABS(params(1:4) - [1.0_DFP, 2.0_DFP, 0.1_DFP, 0.9_DFP]) &
              .LT. tol), "Gardner: GetParameters values")

  CALL obj%GetValue(params=params(1:tsize), suction=0.5_DFP, &
                    isSuction=math%yes, sw=sw, krw=krw)
  CALL OK(ABS(sw - 0.9_DFP) .LT. tol, "Gardner: GetValue with parameters")
END BLOCK

! Test 2: van Genuchten-Mualem model
BLOCK
  TYPE(VanGenuchtenMualemModel_) :: obj
  REAL(DFP) :: params(10), sw, krw
  INTEGER(I4B) :: tsize

  node => NULL()
  CALL toml_get(table, "vgm", node)
  CALL obj%ImportFromToml(table=node)

  CALL OK(TRIM(obj%name) .EQ. "VanGenuchtenMualem", "VGM: name")
  CALL OK(obj%GetTotalParameters() .EQ. 5, "VGM: GetTotalParameters")

  CALL obj%GetParameters(ans=params, tsize=tsize)
  CALL OK(tsize .EQ. 5, "VGM: GetParameters tsize")
  CALL OK(ALL(ABS(params(1:5) - &
                  [2.0_DFP, 1.0_DFP, 0.1_DFP, 0.9_DFP, 0.5_DFP]) &
              .LT. tol), "VGM: GetParameters values")

  CALL obj%GetValue(params=params(1:tsize), suction=0.0_DFP, &
                    isSuction=math%yes, sw=sw, krw=krw)
  CALL OK(ABS(sw - 0.9_DFP) .LT. tol, "VGM: GetValue with parameters")
END BLOCK

node => NULL()
DEALLOCATE (table)
END PROGRAM main
