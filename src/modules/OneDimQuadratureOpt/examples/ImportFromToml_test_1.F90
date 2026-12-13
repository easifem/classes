!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import OneDimQuadratureOpt from a toml table

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: type and order are read; missing keys take default values
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(toml_table) :: table
  INTEGER(I4B) :: qtype
  REAL(DFP) :: alpha, coord(1, 2)
  CALL set_value(table, "quadratureType", "GaussLegendreLobatto")
  CALL set_value(table, "order", 4_I4B)
  CALL obj%ImportFromToml(table=table)
  CALL obj%GetParam(quadratureType=qtype, alpha=alpha, refelemCoord=coord)
  CALL OK(qtype .EQ. qpopt%GaussLegendreLobatto, "type is GLL")
  CALL OK(obj%GetQuadratureOrder() .EQ. 4_I4B, "order is 4")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
  CALL OK(ABS(alpha) .LT. 1.0E-12_DFP, "alpha is the default 0")
  CALL OK(ABS(coord(1, 1) + 1.0_DFP) .LT. 1.0E-12_DFP .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. 1.0E-12_DFP, "coord is [-1,1]")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: nips is read and sizes the rule
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(toml_table) :: table
  REAL(DFP) :: beta
  CALL set_value(table, "quadratureType", "GaussLegendre")
  CALL set_value(table, "nips", 5_I4B)
  CALL set_value(table, "beta", 0.5_DFP)
  CALL obj%ImportFromToml(table=table)
  CALL obj%GetParam(beta=beta)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 5_I4B, "5 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is 0")
  CALL OK(ABS(beta - 0.5_DFP) .LT. 1.0E-12_DFP, "beta is 0.5")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
