!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Set the quadrature type for a hexahedron element
!
! Hexahedron_SetQuadratureType sets the types of directions 1, 2 and 3.
!
! - quadratureType of size 1: one type, homogeneous options.
! - quadratureType of size 3: one type per direction, not homogeneous.
! - two or three of quadratureType1, quadratureType2, quadratureType3:
!   each sets its direction, not homogeneous.
! - only one of them: all directions if homogeneous, else that
!   direction.
! - no argument: nothing changes.
!
! Afterwards isHomogeneous is true only if the three directions share
! the type and the active order (or number of points). One type with
! three different orders gives non-homogeneous options, and
! GetTotalQuadraturePoints counts the points of each direction.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre
INTEGER(I4B), PARAMETER :: gll = qp%GaussLegendreLobatto
INTEGER(I4B), PARAMETER :: gc = qp%GaussChebyshev

CALL e%SetQuietMode(math%yes)

! Test 1: one type
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: types(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gll])
  CALL obj%GetParam(quadratureType=types, isHomogeneous=isHomogeneous)
  CALL OK(ALL(types .EQ. gll) .AND. isHomogeneous, &
          "Hexahedron_SetQuadratureType: size 1")
END BLOCK

! Test 2: one type per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: types(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl, gll, gc])
  CALL obj%GetParam(quadratureType=types, isHomogeneous=isHomogeneous)
  CALL OK(ALL(types .EQ. [gl, gll, gc]) .AND. (.NOT. isHomogeneous), &
          "Hexahedron_SetQuadratureType: size 3")
END BLOCK

! Test 3: quadratureType2 and quadratureType3
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: types(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl])
  CALL obj%Hexahedron_SetQuadratureType(quadratureType2=gll, &
                                        quadratureType3=gc)
  CALL obj%GetParam(quadratureType=types, isHomogeneous=isHomogeneous)
  CALL OK(ALL(types .EQ. [gl, gll, gc]) .AND. (.NOT. isHomogeneous), &
          "Hexahedron_SetQuadratureType: two scalars")
END BLOCK

! Test 4: only quadratureType1 on non-homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: types(3)
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl, gll, gc])
  CALL obj%Hexahedron_SetQuadratureType(quadratureType1=gc)
  CALL obj%GetParam(quadratureType=types)
  CALL OK(ALL(types .EQ. [gc, gll, gc]), &
          "Hexahedron_SetQuadratureType: quadratureType1 only")
END BLOCK

! Test 5: only quadratureType2 on homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: types(3)
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl])
  CALL obj%Hexahedron_SetQuadratureType(quadratureType2=gll)
  CALL obj%GetParam(quadratureType=types)
  CALL OK(ALL(types .EQ. gll), &
          "Hexahedron_SetQuadratureType: homogeneous, one scalar")
END BLOCK

! Test 6: one type, but one order per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Initiate(topoType=elemopt%hexahedron, nsd=3, xidim=3)
  CALL obj%Hexahedron_SetOrder(order=[2, 3, 4])
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl])
  CALL obj%GetParam(isHomogeneous=isHomogeneous)
  CALL OK(.NOT. isHomogeneous, &
          "Hexahedron_SetQuadratureType: different orders, not homogeneous")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          PRODUCT(QuadratureNumber_Hexahedron( &
                  p=2, q=3, r=4, quadType1=gl, quadType2=gl, &
                  quadType3=gl)), &
          "Hexahedron_SetQuadratureType: count with different orders")
END BLOCK

! Test 7: no argument
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: types(3)
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl, gll, gc])
  CALL obj%Hexahedron_SetQuadratureType()
  CALL obj%GetParam(quadratureType=types)
  CALL OK(ALL(types .EQ. [gl, gll, gc]), &
          "Hexahedron_SetQuadratureType: no argument")
END BLOCK

END PROGRAM main
