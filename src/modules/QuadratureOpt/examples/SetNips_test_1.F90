!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the number of integration points of a QuadratureOpt
!
! SetNips sets the number of points of each direction and switches the
! options to nips mode: isNips becomes true and isOrder false.
!
! - If isHomogeneous is true, nips(1) is used in all directions.
! - Otherwise nips(i) sets direction i, and nips1, nips2, nips3 set
!   one direction. Do not pass the scalars when isHomogeneous is true.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: homogeneous, the first entry for all directions
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: nips(3)
  LOGICAL(LGT) :: isOrder, isNips
  CALL obj%SetParam(isHomogeneous=math%yes)
  CALL obj%SetOrder(order=[2])
  CALL obj%SetNips(nips=[4, 1])
  CALL obj%GetParam(nips=nips, isOrder=isOrder, isNips=isNips)
  CALL OK(ALL(nips .EQ. 4), "SetNips: homogeneous")
  CALL OK(isNips .AND. (.NOT. isOrder), "SetNips: switches to nips")
END BLOCK

! Test 2: not homogeneous, one entry per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: nips(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetNips(nips=[2, 3, 4])
  CALL obj%GetParam(nips=nips)
  CALL OK(nips(1) .EQ. 2 .AND. nips(2) .EQ. 3 .AND. nips(3) .EQ. 4, &
          "SetNips: per direction")
END BLOCK

! Test 3: a scalar changes one direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: nips(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetNips(nips=[2, 3, 4])
  CALL obj%SetNips(nips3=6)
  CALL obj%GetParam(nips=nips)
  CALL OK(nips(1) .EQ. 2 .AND. nips(2) .EQ. 3 .AND. nips(3) .EQ. 6, &
          "SetNips: nips3")
END BLOCK

END PROGRAM main
