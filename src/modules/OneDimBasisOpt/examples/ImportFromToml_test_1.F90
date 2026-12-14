!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a spectral OneDimBasisOpt from a toml table

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
TYPE(toml_table) :: table

CALL e%SetQuietMode(math%yes)

CALL set_value(table, "baseContinuity", "H1")
CALL set_value(table, "baseInterpolation", "LagrangeInterpolation")
CALL set_value(table, "ipType", "GaussLegendreLobatto")
CALL set_value(table, "order", 2_I4B)
CALL set_value(table, "isSpectral", .TRUE.)

CALL obj%ImportFromToml(table=table)

! Test 1: names and order
BLOCK
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "case name is H1LAGR")
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is 2")
  CALL OK(obj%GetTotalDOF() .EQ. 3_I4B, "tdof is 3")
END BLOCK

! Test 2: ipType is read from its name
BLOCK
  INTEGER(I4B) :: ipType
  CALL obj%GetParam(ipType=ipType)
  CALL OK(ipType .EQ. ipopt%GaussLegendreLobatto, "ipType is GLL")
END BLOCK

! Test 3: spectral, so the quadrature uses the interpolation points
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, "quadrature type is GLL")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "nips is tdof")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
