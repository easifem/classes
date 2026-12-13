!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy one OneDimQuadratureOpt into another

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj, obj2

CALL e%SetQuietMode(math%yes)

CALL obj2%Initiate(quadratureType=qpopt%GaussLegendreLobatto, &
                   order=4_I4B, alpha=0.5_DFP, &
                   refelemCoord=RESHAPE([0.0_DFP, 2.0_DFP], [1, 2]))

CALL obj%Copy(obj2)

! Test 1: type, order and size are copied
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. qpopt%GaussLegendreLobatto, "type is copied")
  CALL OK(obj%GetQuadratureOrder() .EQ. 4_I4B, "order is copied")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          obj2%GetTotalQuadraturePoints(), "number of points is copied")
END BLOCK

! Test 2: alpha and reference coordinates are copied
BLOCK
  REAL(DFP) :: alpha, coord(1, 2)
  CALL obj%GetParam(alpha=alpha, refelemCoord=coord)
  CALL OK(ABS(alpha - 0.5_DFP) .LT. 1.0E-12_DFP, "alpha is copied")
  CALL OK(ABS(coord(1, 2) - 2.0_DFP) .LT. 1.0E-12_DFP, &
          "refelemCoord is copied")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
