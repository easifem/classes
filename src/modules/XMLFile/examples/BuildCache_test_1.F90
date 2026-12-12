!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read an open XMLFile into a character cache
!
! BuildCache reads the whole open file into an array of characters.
! Each line ends with a line feed in the cache. Trailing blanks of a
! line are dropped. BuildCache closes the file at the end.
!
! XMLFile_data_2.xml has two lines of 55 and 8 characters, so the
! cache has 55 + 1 + 8 + 1 = 65 characters.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

TYPE(XMLFile_) :: obj
CHARACTER(1), ALLOCATABLE :: cache(:)
INTEGER(I4B) :: nchars

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./XMLFile_data_2.xml", mode="READ")
CALL obj%OPEN()
CALL obj%BuildCache(nchars=nchars, fileCache=cache)

! Test 1: number of characters and size of the cache
BLOCK
  CALL OK(nchars .EQ. 65, "BuildCache: nchars")
  CALL OK(SIZE(cache) .EQ. 65, "BuildCache: size of cache")
END BLOCK

! Test 2: content of the cache
BLOCK
  CALL OK(cache(1) .EQ. "<", "BuildCache: first character")
  CALL OK(cache(56) .EQ. CHAR(10), "BuildCache: end of line 1")
  CALL OK(cache(57) .EQ. "<", "BuildCache: start of line 2")
  CALL OK(cache(65) .EQ. CHAR(10), "BuildCache: end of line 2")
END BLOCK

! Test 3: the file is closed after BuildCache
BLOCK
  CALL OK(.NOT. obj%IsOpen(), "BuildCache: file is closed")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
