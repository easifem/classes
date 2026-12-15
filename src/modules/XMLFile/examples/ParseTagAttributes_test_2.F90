!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read attribute values that contain "="
!
! An attribute value can contain "=", for example in a URL.
! parseTagAttributes must not take such a "=" as a new attribute.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: parseTagAttributes
IMPLICIT NONE

TYPE(String), ALLOCATABLE :: names(:), values(:)
INTEGER(I4B) :: n, ierr

CALL e%SetQuietMode(math%yes)

! Test 1: one "=" inside a value
CALL parseTagAttributes(chars='<a h="b=c">', tAttributes=n, &
                        attrNames=names, attrValues=values, ierr=ierr)
CALL OK(ierr .EQ. 0, "parseTagAttributes (= in value): ierr = 0")
CALL OK(n .EQ. 1, "parseTagAttributes (= in value): 1 attribute")
CALL OK(HasPair(1, "h", "b=c"), "parseTagAttributes (= in value): h")

! Test 2: "==" and the other quote inside values, and an empty value
CALL parseTagAttributes(chars='<a u="x == 1" v=''k="2"'' w=""/>', &
                        tAttributes=n, attrNames=names, &
                        attrValues=values, ierr=ierr)
CALL OK(ierr .EQ. 0, "parseTagAttributes (== in value): ierr = 0")
CALL OK(n .EQ. 3, "parseTagAttributes (== in value): 3 attributes")
CALL OK(HasPair(1, "u", "x == 1"), "parseTagAttributes (== in value): u")
CALL OK(HasPair(2, "v", 'k="2"'), "parseTagAttributes (== in value): v")
CALL OK(HasPair(3, "w", ""), "parseTagAttributes (== in value): w")

! Test 3: blanks around "=" outside the values
CALL parseTagAttributes(chars='<a p = "q=1" r = ''s''>', tAttributes=n, &
                        attrNames=names, attrValues=values, ierr=ierr)
CALL OK(ierr .EQ. 0, "parseTagAttributes (blanks): ierr = 0")
CALL OK(n .EQ. 2, "parseTagAttributes (blanks): 2 attributes")
CALL OK(HasPair(1, "p", "q=1"), "parseTagAttributes (blanks): p")
CALL OK(HasPair(2, "r", "s"), "parseTagAttributes (blanks): r")

! Test 4: an attribute without a name
CALL parseTagAttributes(chars='<a ="1">', tAttributes=n, &
                        attrNames=names, attrValues=values, ierr=ierr)
CALL OK(ierr .EQ. -3, "parseTagAttributes (no name): ierr = -3")
CALL OK(n .EQ. 0, "parseTagAttributes (no name): 0 attributes")

! Test 5: a value without quotes
CALL parseTagAttributes(chars='<a x=1>', tAttributes=n, &
                        attrNames=names, attrValues=values, ierr=ierr)
CALL OK(ierr .EQ. -4, "parseTagAttributes (no quotes): ierr = -4")
CALL OK(n .EQ. 0, "parseTagAttributes (no quotes): 0 attributes")

CONTAINS

! True if attribute ii was read and has the given name and value
FUNCTION HasPair(ii, name, val) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ii
    !! attribute number
  CHARACTER(LEN=*), INTENT(IN) :: name
    !! expected name
  CHARACTER(LEN=*), INTENT(IN) :: val
    !! expected value
  LOGICAL(LGT) :: ans
    !! result

  ans = .FALSE.
  IF (ierr .NE. 0 .OR. n .LT. ii) RETURN
  ans = names(ii) == name .AND. values(ii) == val
END FUNCTION HasPair

END PROGRAM main
