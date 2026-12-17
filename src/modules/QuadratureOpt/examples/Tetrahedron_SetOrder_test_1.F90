!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set the order of accuracy for a tetrahedron element
!
! Tetrahedron_SetOrder uses one order in all directions. It makes the
! options homogeneous and switches them to order mode.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam(isHomogeneous=math%no, nips=[3, 3, 3])
CALL obj%Tetrahedron_SetOrder(order=3)

! Test 1: the order in all directions
BLOCK
  INTEGER(I4B) :: order(3)
  CALL obj%GetParam(order=order)
  CALL OK(ALL(order .EQ. 3), "Tetrahedron_SetOrder: all directions")
END BLOCK

! Test 2: the flags
BLOCK
  LOGICAL(LGT) :: isHomogeneous, isOrder, isNips
  CALL obj%GetParam(isHomogeneous=isHomogeneous, isOrder=isOrder, &
                    isNips=isNips)
  CALL OK(isHomogeneous, "Tetrahedron_SetOrder: isHomogeneous")
  CALL OK(isOrder .AND. (.NOT. isNips), "Tetrahedron_SetOrder: order mode")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
