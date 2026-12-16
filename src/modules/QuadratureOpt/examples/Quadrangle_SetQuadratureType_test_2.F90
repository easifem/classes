!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Quadrangle_SetQuadratureType without arguments, stored name
!
! Without arguments the options keep their quadrature types. An empty
! quadratureType array counts as absent. The routine also updates the
! name of the rule, which Display writes once per direction. This test
! writes to a file and counts the names.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./Quadrangle_SetQuadratureType_test_2.txt"
CHARACTER(*), PARAMETER :: gllName = "GAUSSLEGENDRELOBATTO"
INTEGER(I4B), PARAMETER :: gl = ipopt%GaussLegendre
INTEGER(I4B), PARAMETER :: gll = ipopt%GaussLegendreLobatto
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(isHomogeneous=math%yes, quadratureType=[gl], &
                  topoType=elemopt%quadrangle, nsd=2, xidim=2)

! Test 1: one rule, all three names change
BLOCK
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gll])
  CALL OK(CountName(obj, gllName) .EQ. 3, &
          "Quadrangle_SetQuadratureType: names, size 1")
END BLOCK

! Test 2: no argument, nothing changes
BLOCK
  INTEGER(I4B) :: qt(3)
  LOGICAL(LGT) :: isHomogeneous
  CALL obj%Quadrangle_SetQuadratureType()
  CALL obj%GetParam(quadratureType=qt, isHomogeneous=isHomogeneous)
  CALL OK(ALL(qt .EQ. gll) .AND. isHomogeneous, &
          "Quadrangle_SetQuadratureType: no argument")
  CALL OK(CountName(obj, gllName) .EQ. 3, &
          "Quadrangle_SetQuadratureType: names, no argument")
END BLOCK

! Test 3: an empty array counts as absent
BLOCK
  INTEGER(I4B) :: qt(3), noType(0)
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=noType)
  CALL obj%GetParam(quadratureType=qt)
  CALL OK(ALL(qt .EQ. gll), "Quadrangle_SetQuadratureType: empty array")
END BLOCK

! Test 4: one scalar on homogeneous options changes all names
BLOCK
  CALL obj%Quadrangle_SetQuadratureType(quadratureType1=gl)
  CALL OK(CountName(obj, gllName) .EQ. 0, &
          "Quadrangle_SetQuadratureType: names, homogeneous, one scalar")
END BLOCK

! Test 5: one rule per direction, then only direction 2
BLOCK
  CALL obj%Quadrangle_SetQuadratureType(quadratureType=[gll, gl])
  CALL OK(CountName(obj, gllName) .EQ. 1, &
          "Quadrangle_SetQuadratureType: names, size 2")
  CALL obj%Quadrangle_SetQuadratureType(quadratureType2=gll)
  CALL OK(CountName(obj, gllName) .EQ. 2, &
          "Quadrangle_SetQuadratureType: names, quadratureType2 only")
END BLOCK

! Test 6: both scalars
BLOCK
  CALL obj%Quadrangle_SetQuadratureType(quadratureType1=gl, &
                                        quadratureType2=gll)
  CALL OK(CountName(obj, gllName) .EQ. 1, &
          "Quadrangle_SetQuadratureType: names, both scalars")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Display the options and count the lines that contain name.
FUNCTION CountName(opt, name) RESULT(ans)
  TYPE(QuadratureOpt_), INTENT(IN) :: opt
  !! options to display
  CHARACTER(*), INTENT(IN) :: name
  !! name to look for
  INTEGER(I4B) :: ans
  !! number of lines
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = 0
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL opt%Display(msg="options", unitNo=unitNo)
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, name) .GT. 0) ans = ans + 1
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")
END FUNCTION CountName

END PROGRAM main
