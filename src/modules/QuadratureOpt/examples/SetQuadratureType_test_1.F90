!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the quadrature type of a QuadratureOpt
!
! SetQuadratureType sets the rule of each direction.
!
! - If isHomogeneous is true, quadratureType(1) is used in all
!   directions.
! - Otherwise quadratureType(i) sets direction i, and the scalars
!   quadratureType1, quadratureType2, quadratureType3 set one direction.
!   Do not pass the scalars when isHomogeneous is true.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: homogeneous, the first entry for all directions
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3)
  CALL obj%SetParam(isHomogeneous=math%yes)
  CALL obj%SetQuadratureType(quadratureType=[ipopt%GaussLegendreLobatto, &
                                             ipopt%GaussLegendre])
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(ALL(qt .EQ. ipopt%GaussLegendreLobatto), &
          "SetQuadratureType: homogeneous")
END BLOCK

! Test 2: not homogeneous, one entry per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetQuadratureType(quadratureType=[ipopt%GaussLegendreLobatto, &
                                             ipopt%GaussLegendre, &
                                             ipopt%GaussLegendreLobatto])
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(qt(1) .EQ. ipopt%GaussLegendreLobatto .AND. &
          qt(2) .EQ. ipopt%GaussLegendre .AND. &
          qt(3) .EQ. ipopt%GaussLegendreLobatto, &
          "SetQuadratureType: per direction")

  ! Test 3: a scalar changes one direction
  CALL obj%SetQuadratureType(quadratureType2=ipopt%GaussLegendreLobatto)
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(ALL(qt .EQ. ipopt%GaussLegendreLobatto), &
          "SetQuadratureType: quadratureType2")
END BLOCK

END PROGRAM main
