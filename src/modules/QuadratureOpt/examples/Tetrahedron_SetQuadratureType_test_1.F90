!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set the quadrature type for a tetrahedron element
!
! Tetrahedron_SetQuadratureType makes the options homogeneous and uses
! one rule in all directions.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam(isHomogeneous=math%no)
CALL obj%Tetrahedron_SetQuadratureType( &
  quadratureType=ipopt%GaussLegendreLobatto)

! Test 1: the options become homogeneous
BLOCK
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%GetParam(isHomogeneous=isHomogeneous)
  CALL OK(isHomogeneous, "Tetrahedron_SetQuadratureType: isHomogeneous")
END BLOCK

! Test 2: the rule is set in all directions
BLOCK
  INTEGER(I4B) :: qt(3)
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(ALL(qt .EQ. ipopt%GaussLegendreLobatto), &
          "Tetrahedron_SetQuadratureType: all directions")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
