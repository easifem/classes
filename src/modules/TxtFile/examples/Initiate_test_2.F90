!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate a TxtFile with a separator and a comment symbol
!
! The read routines use the separator and the comment symbol given to
! Initiate. The arguments separator and commentSymbol of a read
! routine replace them for that call. The test writes a file with a
! comma as separator and "%" as comment symbol, and reads it back.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Initiate_test_2_out.txt"
TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! The file holds a comment, then the lines 1,2,3 and 4,5
CALL obj%Initiate(filename=fname, status="REPLACE", action="WRITE", &
                  separator=",", comment="%")
CALL obj%OPEN()
CALL obj%WRITE(val="% a, comment")
CALL obj%WRITE(val=[1_I4B, 2_I4B, 3_I4B], orient="ROW")
CALL obj%WRITE(val=[4_I4B, 5_I4B], orient="ROW")
CALL obj%DEALLOCATE()

CALL obj%Initiate(filename=fname, status="OLD", action="READ", &
                  separator=",", comment="%")
CALL obj%OPEN()

! Test 1: count records and values
BLOCK
  INTEGER(I4B) :: bounds(2)

  CALL OK(obj%GetTotalRecords(ignoreComment=math%yes) .EQ. 2, &
          "GetTotalRecords: comment symbol of the file")
  CALL OK(obj%GetTotalData(ignoreComment=math%yes) .EQ. 5, &
          "GetTotalData: separator of the file")
  bounds = obj%GetTotalDataBounds(ignoreComment=math%yes)
  CALL OK(ALL(bounds .EQ. [2, 3]), &
          "GetTotalDataBounds: separator of the file")
END BLOCK

! Test 2: read a vector
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivec(:)
  LOGICAL :: isok

  CALL obj%READ(val=ivec, ignoreComment=math%yes)
  isok = SIZE(ivec) .EQ. 5
  CALL OK(isok, "Read (vector): 5 values")
  IF (isok) CALL OK(ALL(ivec .EQ. [1, 2, 3, 4, 5]), "Read (vector)")
END BLOCK

! Test 3: read a matrix
BLOCK
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)
  LOGICAL :: isok

  CALL obj%READ(val=imat, ignoreComment=math%yes)
  isok = ALL(SHAPE(imat) .EQ. [2, 3])
  CALL OK(isok, "Read (matrix): shape")
  IF (isok) CALL OK(ALL(imat(1, :) .EQ. [1, 2, 3]), "Read (matrix)")
END BLOCK

! Test 4: read one IntVector_ for the file and one for each record
BLOCK
  TYPE(IntVector_) :: ivec
  TYPE(IntVector_), ALLOCATABLE :: ivecs(:)
  LOGICAL :: isok

  CALL obj%READ(val=ivec, ignoreComment=math%yes)
  isok = ivec%tsize .EQ. 5
  CALL OK(isok, "Read (IntVector_): 5 values")
  IF (isok) CALL OK(ALL(ivec%val(1:5) .EQ. [1, 2, 3, 4, 5]), &
                    "Read (IntVector_)")

  CALL obj%READ(val=ivecs, ignoreComment=math%yes)
  isok = SIZE(ivecs) .EQ. 2
  CALL OK(isok, "Read (IntVector_ array): 2 records")
  IF (isok) CALL OK(ivecs(2)%tsize .EQ. 2, &
                    "Read (IntVector_ array): record 2 has 2 values")
END BLOCK

! Test 5: the arguments replace the symbols of the file
BLOCK
  CALL OK(obj%GetTotalData(ignoreComment=math%yes, separator=" ") &
          .EQ. 2, "GetTotalData: separator=' '")
  CALL OK(obj%GetTotalRecords(ignoreComment=math%yes, &
                              commentSymbol="#") .EQ. 3, &
          "GetTotalRecords: commentSymbol='#'")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

END PROGRAM main
