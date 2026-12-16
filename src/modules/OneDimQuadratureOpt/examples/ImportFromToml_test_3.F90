!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Import the reference element domain from a toml table

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: "Unit" gives the domain "U" and the end points [0, 1]
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(toml_table) :: table
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: coord(1, 2), x
  CHARACTER(1) :: domain
  CALL set_value(table, "quadratureType", "GaussLegendre")
  CALL set_value(table, "order", 3_I4B)
  CALL set_value(table, "refelemDomain", "Unit")
  CALL obj%ImportFromToml(table=table)
  CALL obj%GetParam(refelemCoord=coord, refelemDomain=domain)
  CALL OK(domain .EQ. "U", "Unit: domain is U")
  CALL OK(ABS(coord(1, 1)) .LT. tol .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. tol, "Unit: coord is [0,1]")

  CALL obj%GetQuadraturePoints(quad=quad)
  x = 0.5_DFP / SQRT(3.0_DFP)
  CALL OK(ABS(quad%points(1, 1) - (0.5_DFP - x)) .LT. tol .AND. &
          ABS(quad%points(1, 2) - (0.5_DFP + x)) .LT. tol, &
          "Unit: points are (1 -+ 1/sqrt(3))/2")
  CALL OK(ABS(SUM(quad%points(2, :)) - 1.0_DFP) .LT. tol, &
          "Unit: weights sum to 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: lower case names are accepted
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(toml_table) :: table
  REAL(DFP) :: coord(1, 2)
  CHARACTER(1) :: domain
  CALL set_value(table, "order", 3_I4B)
  CALL set_value(table, "refelemDomain", "unit")
  CALL obj%ImportFromToml(table=table)
  CALL obj%GetParam(refelemCoord=coord, refelemDomain=domain)
  CALL OK(domain .EQ. "U", "unit: domain is U")
  CALL OK(ABS(coord(1, 1)) .LT. tol .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. tol, "unit: coord is [0,1]")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: "Biunit" and a missing key give "B" and [-1, 1]
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(toml_table) :: table1, table2
  REAL(DFP) :: coord(1, 2)
  CHARACTER(1) :: domain
  CALL set_value(table1, "order", 3_I4B)
  CALL set_value(table1, "refelemDomain", "Biunit")
  CALL obj%ImportFromToml(table=table1)
  CALL obj%GetParam(refelemCoord=coord, refelemDomain=domain)
  CALL OK(domain .EQ. "B", "Biunit: domain is B")
  CALL OK(ABS(coord(1, 1) + 1.0_DFP) .LT. tol .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. tol, "Biunit: coord is [-1,1]")

  CALL set_value(table2, "order", 3_I4B)
  CALL obj%ImportFromToml(table=table2)
  CALL obj%GetParam(refelemCoord=coord, refelemDomain=domain)
  CALL OK(domain .EQ. "B", "no key: domain is B")
  CALL OK(ABS(coord(1, 1) + 1.0_DFP) .LT. tol .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. tol, "no key: coord is [-1,1]")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: refelemCoord wins over the end points of refelemDomain
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  REAL(DFP) :: coord(1, 2)
  CHARACTER(1) :: domain
  CALL obj%ImportFromToml(tomlName="quadOpt", &
                          filename="ImportFromToml_test_3.toml")
  CALL obj%GetParam(refelemCoord=coord, refelemDomain=domain)
  CALL OK(domain .EQ. "U", "with coord: domain is U")
  CALL OK(ABS(coord(1, 1)) .LT. tol .AND. &
          ABS(coord(1, 2) - 2.0_DFP) .LT. tol, "with coord: coord is [0,2]")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
