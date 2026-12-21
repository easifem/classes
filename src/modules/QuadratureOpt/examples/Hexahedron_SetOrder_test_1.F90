!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Set the order of accuracy for a hexahedron element
!
! Hexahedron_SetOrder sets the orders of directions 1, 2 and 3 and
! switches the options to order mode.
!
! - order of size 1: one order, homogeneous options.
! - order of size 3: one order per direction, not homogeneous.
! - two or three of order1, order2, order3: each sets its direction,
!   not homogeneous.
! - only one of them: all directions if homogeneous, else that
!   direction.
! - no argument: nothing changes.
!
! Afterwards isHomogeneous is true only if the three directions share
! the order and the quadrature type. One order with three different
! types gives non-homogeneous options, and GetTotalQuadraturePoints
! counts the points of each direction.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: one order
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isHomogeneous, isOrder, isNips
  CALL obj%Initiate(nips=[2])
  CALL obj%Hexahedron_SetOrder(order=[2])
  CALL obj%GetParam(order=order, isHomogeneous=isHomogeneous, &
                    isOrder=isOrder, isNips=isNips)
  CALL OK(ALL(order .EQ. 2) .AND. isHomogeneous, &
          "Hexahedron_SetOrder: size 1")
  CALL OK(isOrder .AND. (.NOT. isNips), "Hexahedron_SetOrder: order mode")
END BLOCK

! Test 2: one order per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Hexahedron_SetOrder(order=[2, 3, 4])
  CALL obj%GetParam(order=order, isHomogeneous=isHomogeneous)
  CALL OK(ALL(order .EQ. [2, 3, 4]) .AND. (.NOT. isHomogeneous), &
          "Hexahedron_SetOrder: size 3")
END BLOCK

! Test 3: order1 and order3
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Hexahedron_SetOrder(order=[1])
  CALL obj%Hexahedron_SetOrder(order1=4, order3=5)
  CALL obj%GetParam(order=order, isHomogeneous=isHomogeneous)
  CALL OK(ALL(order .EQ. [4, 1, 5]) .AND. (.NOT. isHomogeneous), &
          "Hexahedron_SetOrder: two scalars")
END BLOCK

! Test 4: only order2 on non-homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%Hexahedron_SetOrder(order=[2, 3, 4])
  CALL obj%Hexahedron_SetOrder(order2=6)
  CALL obj%GetParam(order=order)
  CALL OK(ALL(order .EQ. [2, 6, 4]), "Hexahedron_SetOrder: order2 only")
END BLOCK

! Test 5: only order3 on homogeneous options
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%Hexahedron_SetOrder(order=[2])
  CALL obj%Hexahedron_SetOrder(order3=7)
  CALL obj%GetParam(order=order)
  CALL OK(ALL(order .EQ. 7), "Hexahedron_SetOrder: homogeneous, one scalar")
END BLOCK

! Test 6: one order, but one type per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  LOGICAL(LGT) :: isHomogeneous
  INTEGER(I4B), PARAMETER :: types(3) = [ipopt%GaussLegendre, &
                              ipopt%GaussLegendreLobatto, ipopt%GaussLegendre]
  CALL obj%Initiate(topoType=elemopt%hexahedron, nsd=3, xidim=3)
  CALL obj%Hexahedron_SetQuadratureType(quadratureType=types)
  CALL obj%Hexahedron_SetOrder(order=[3])
  CALL obj%GetParam(isHomogeneous=isHomogeneous)
  CALL OK(.NOT. isHomogeneous, &
          "Hexahedron_SetOrder: different types, not homogeneous")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          PRODUCT(QuadratureNumber_Hexahedron( &
                  p=3, q=3, r=3, quadType1=types(1), &
                  quadType2=types(2), quadType3=types(3))), &
          "Hexahedron_SetOrder: count with different types")
END BLOCK

! Test 7: no argument
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: order(3)
  CALL obj%Hexahedron_SetOrder(order=[2, 3, 4])
  CALL obj%Hexahedron_SetOrder()
  CALL obj%GetParam(order=order)
  CALL OK(ALL(order .EQ. [2, 3, 4]), "Hexahedron_SetOrder: no argument")
END BLOCK

END PROGRAM main
