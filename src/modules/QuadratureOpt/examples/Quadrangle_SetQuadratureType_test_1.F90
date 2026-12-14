!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the quadrature type for a quadrangle element
!
! Quadrangle_SetQuadratureType sets the rules of directions 1 and 2.
!
! - quadratureType of size 1: one rule, homogeneous options.
! - quadratureType of size 2: one rule per direction, not homogeneous.
! - quadratureType1 and quadratureType2 together: as size 2.
! - only one of them: all directions if homogeneous, else that
!   direction.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: gl = ipopt%GaussLegendre
INTEGER(I4B), PARAMETER :: gll = ipopt%GaussLegendreLobatto

CALL e%SetQuietMode(math%yes)

! Test 1: one rule
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gll])
  CALL obj%GetParam(quadratureType=qt, isHomogeneous=isHomogeneous)
  CALL OK(ALL(qt .EQ. gll) .AND. isHomogeneous, &
          "Quadrangle_SetQuadratureType: size 1")
END BLOCK

! Test 2: one rule per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gll, gl])
  CALL obj%GetParam(quadratureType=qt, isHomogeneous=isHomogeneous)
  CALL OK(qt(1) .EQ. gll .AND. qt(2) .EQ. gl .AND. &
          (.NOT. isHomogeneous), "Quadrangle_SetQuadratureType: size 2")
END BLOCK

! Test 3: quadratureType1 and quadratureType2
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3)
  CALL obj%Quadrangle_SetQuadratureType(quadratureType1=gl, &
                                        quadratureType2=gll)
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(qt(1) .EQ. gl .AND. qt(2) .EQ. gll, &
          "Quadrangle_SetQuadratureType: both scalars")
END BLOCK

! Test 4: only quadratureType2 on non-homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3)
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gl, gl])
  CALL obj%Quadrangle_SetQuadratureType(quadratureType2=gll)
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(qt(1) .EQ. gl .AND. qt(2) .EQ. gll, &
          "Quadrangle_SetQuadratureType: quadratureType2 only")
END BLOCK

! Test 5: only quadratureType1 on homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3)
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gl])
  CALL obj%Quadrangle_SetQuadratureType(quadratureType1=gll)
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(ALL(qt .EQ. gll), &
          "Quadrangle_SetQuadratureType: homogeneous, one scalar")
END BLOCK

END PROGRAM main
