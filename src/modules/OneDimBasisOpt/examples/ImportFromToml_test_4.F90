!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Import OneDimBasisOpt and print the toml table
!
! The test reads the table basis of ImportFromToml_test_2.toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_2.toml"

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml true prints the table and imports the data
BLOCK
  CALL obj%ImportFromToml(tomlName="basis", filename=filename, &
                          printToml=math%yes)
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "printToml true: order is 3")
  CALL OK(obj%GetQuadratureOrder() .EQ. 6_I4B, &
          "printToml true: quadrature order is 6")
END BLOCK

! Test 2: printToml false prints nothing and imports the data
BLOCK
  CALL obj%ImportFromToml(tomlName="basis", filename=filename, &
                          printToml=math%no)
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "printToml false: order is 3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
