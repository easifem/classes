!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import OneDimQuadratureOpt from a toml file

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! The file has a [quadOpt] table on the line [0, 2].
CALL obj%ImportFromToml(tomlName="quadOpt", &
                        filename="ImportFromToml_test_2.toml")

! Test 1: type and order
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. qpopt%GaussLegendre, "type is GL")
  CALL OK(obj%GetQuadratureOrder() .EQ. 3_I4B, "order is 3")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "2 points")
END BLOCK

! Test 2: reference coordinates
BLOCK
  REAL(DFP) :: coord(1, 2)
  CALL obj%GetParam(refelemCoord=coord)
  CALL OK(ABS(coord(1, 1)) .LT. tol .AND. &
          ABS(coord(1, 2) - 2.0_DFP) .LT. tol, "coord is [0,2]")
END BLOCK

! Test 3: points lie in [0, 2] and weights sum to 2
BLOCK
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: x
  CALL obj%GetQuadraturePoints(quad=quad)
  x = 1.0_DFP / SQRT(3.0_DFP)
  CALL OK(ABS(quad%points(1, 1) - (1.0_DFP - x)) .LT. tol .AND. &
          ABS(quad%points(1, 2) - (1.0_DFP + x)) .LT. tol, &
          "points are 1 -+ 1/sqrt(3)")
  CALL OK(ABS(SUM(quad%points(2, :)) - 2.0_DFP) .LT. tol, &
          "weights sum to 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
