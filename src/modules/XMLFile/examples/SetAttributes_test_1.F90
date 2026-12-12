!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a list of attributes to an XMLTag
!
! SetAttributes calls SetAttribute for each pair of names(i) and
! values(i). The attributes are appended in order.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetName(String("Piece"))
CALL obj%SetAttributes( &
  names=[String("NumberOfPoints"), String("NumberOfCells")], &
  values=[String('"4"'), String('"1"')])

! Test 1: both attributes are stored in order
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  CALL obj%GetAttributes(names=names, values=values)
  CALL OK(SIZE(names) .EQ. 2, "SetAttributes: 2 attributes")
  CALL OK(names(1) == "NumberOfPoints", "SetAttributes: name 1")
  CALL OK(names(2) == "NumberOfCells", "SetAttributes: name 2")
END BLOCK

! Test 2: the start tag shows the attributes
BLOCK
  CALL OK(obj%StartTag() .EQ. &
          '<Piece NumberOfPoints="4" NumberOfCells="1">', &
          "SetAttributes: StartTag")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
