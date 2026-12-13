!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an EquationParser from a table of a TOML file
!
! ImportFromToml(tomlName, filename) opens the TOML file, finds the
! table tomlName and reads its keys expression and vars. The file
! ImportFromToml_test_2.toml has two tables:
!
! [parser]
! expression = "x*x + 2*x + 1"
! vars = ["x"]
!
! [heat]
! expression = "exp(-0.1*x)*sin(x)"
! vars = "x"
!
! Each table has one variable. With more than one name in vars,
! ImportFromToml may keep only the first name, because the isScalar
! flag it reads from TomlUtility GetValue is never set (see the
! proposed issue in plans/results/EquationParser.json).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: table [parser], vars is an array with one name
BLOCK
  TYPE(EquationParser_) :: obj
  REAL(DFP) :: ans

  CALL obj%ImportFromToml(tomlName="parser", filename=filename)
  ans = obj%Evaluate([3.0_DFP])
  CALL OK(ABS(ans - 16.0_DFP) .LT. tol, "ImportFromToml: [parser]")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: table [heat], vars is one string
BLOCK
  TYPE(EquationParser_) :: obj
  REAL(DFP) :: ans, want

  CALL obj%ImportFromToml(tomlName="heat", filename=filename)
  ans = obj%Evaluate([0.5_DFP])
  want = EXP(-0.1_DFP * 0.5_DFP) * SIN(0.5_DFP)
  CALL OK(ABS(ans - want) .LT. tol, "ImportFromToml: [heat]")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
