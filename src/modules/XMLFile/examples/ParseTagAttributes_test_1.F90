!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the attributes of an XML start tag
!
! parseTagAttributes finds each name="value" (or name='value') pair in
! a start tag. It returns the names, the values without quotes and an
! error code: 0 on success, -1 if chars is not a tag, -2 if "==" is
! found.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: parseTagAttributes
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: two attributes in double quotes
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  INTEGER(I4B) :: n, ierr
  CALL parseTagAttributes(chars='<Piece a="1" b="two">', tAttributes=n, &
                          attrNames=names, attrValues=values, ierr=ierr)
  CALL OK(ierr .EQ. 0, "parseTagAttributes: ierr = 0")
  CALL OK(n .EQ. 2, "parseTagAttributes: 2 attributes")
  CALL OK(names(1) == "a" .AND. names(2) == "b", &
          "parseTagAttributes: names")
  CALL OK(values(1) == "1" .AND. values(2) == "two", &
          "parseTagAttributes: values without quotes")
END BLOCK

! Test 2: single quotes and an empty-element tag
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  INTEGER(I4B) :: n, ierr
  CALL parseTagAttributes(chars="<c y='2'/>", tAttributes=n, &
                          attrNames=names, attrValues=values, ierr=ierr)
  CALL OK(ierr .EQ. 0 .AND. n .EQ. 1, "parseTagAttributes: one attribute")
  CALL OK(values(1) == "2", "parseTagAttributes: single quotes")
END BLOCK

! Test 3: a tag without attributes
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  INTEGER(I4B) :: n, ierr
  CALL parseTagAttributes(chars="<a>", tAttributes=n, &
                          attrNames=names, attrValues=values, ierr=ierr)
  CALL OK(ierr .EQ. 0, "parseTagAttributes (none): ierr = 0")
  CALL OK(n .EQ. 0, "parseTagAttributes (none): 0 attributes")
END BLOCK

! Test 4: chars that is not a tag
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  INTEGER(I4B) :: n, ierr
  CALL parseTagAttributes(chars="abc", tAttributes=n, &
                          attrNames=names, attrValues=values, ierr=ierr)
  CALL OK(ierr .EQ. -1, "parseTagAttributes (not a tag): ierr = -1")
  CALL OK(n .EQ. 0, "parseTagAttributes (not a tag): 0 attributes")
END BLOCK

! Test 5: "==" in the tag
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  INTEGER(I4B) :: n, ierr
  CALL parseTagAttributes(chars='<a x=="1">', tAttributes=n, &
                          attrNames=names, attrValues=values, ierr=ierr)
  CALL OK(ierr .EQ. -2, "parseTagAttributes (==): ierr = -2")
  CALL OK(n .EQ. 0, "parseTagAttributes (==): 0 attributes")
END BLOCK

END PROGRAM main
