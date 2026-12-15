!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The format name of EncodeVTKDataArray can be in any case
!
! EncodeVTKDataArray reads fmt by one rule for arrays of all ranks:
! it is "ASCII" or "BINARY", in upper or lower case. Trailing blanks
! do not matter. Each check compares the text for a lower case name
! with the text for the upper case name.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKDataArrayEncoder, ONLY: EncodeVTKDataArray
IMPLICIT NONE

INTEGER(I4B) :: ii
REAL(DFP), PARAMETER :: x1(4) = [(REAL(ii, DFP), ii=1, 4)]
REAL(DFP), PARAMETER :: x2(2, 2) = RESHAPE(x1, [2, 2])
REAL(DFP), PARAMETER :: x3(2, 1, 2) = RESHAPE(x1, [2, 1, 2])
REAL(DFP), PARAMETER :: x4(1, 2, 1, 2) = RESHAPE(x1, [1, 2, 1, 2])

CALL e%SetQuietMode(math%yes)

! Test 1: rank-1 array
BLOCK
  CALL CheckSame(EncodeVTKDataArray(x=x1, fmt="ascii"), &
                 EncodeVTKDataArray(x=x1, fmt="ASCII"), "rank1 ascii")
  CALL CheckSame(EncodeVTKDataArray(x=x1, fmt="binary"), &
                 EncodeVTKDataArray(x=x1, fmt="BINARY"), "rank1 binary")
END BLOCK

! Test 2: rank-2 array
BLOCK
  CALL CheckSame(EncodeVTKDataArray(x=x2, fmt="ascii"), &
                 EncodeVTKDataArray(x=x2, fmt="ASCII"), "rank2 ascii")
  CALL CheckSame(EncodeVTKDataArray(x=x2, fmt="binary"), &
                 EncodeVTKDataArray(x=x2, fmt="BINARY"), "rank2 binary")
  CALL CheckSame(EncodeVTKDataArray(x=x2, fmt="ascii  "), &
                 EncodeVTKDataArray(x=x2, fmt="ASCII"), &
                 "rank2 ascii with trailing blanks")
END BLOCK

! Test 3: rank-3 array
BLOCK
  CALL CheckSame(EncodeVTKDataArray(x=x3, fmt="ascii"), &
                 EncodeVTKDataArray(x=x3, fmt="ASCII"), "rank3 ascii")
  CALL CheckSame(EncodeVTKDataArray(x=x3, fmt="binary"), &
                 EncodeVTKDataArray(x=x3, fmt="BINARY"), "rank3 binary")
END BLOCK

! Test 4: rank-4 array
BLOCK
  CALL CheckSame(EncodeVTKDataArray(x=x4, fmt="ascii"), &
                 EncodeVTKDataArray(x=x4, fmt="ASCII"), "rank4 ascii")
  CALL CheckSame(EncodeVTKDataArray(x=x4, fmt="binary"), &
                 EncodeVTKDataArray(x=x4, fmt="BINARY"), "rank4 binary")
END BLOCK

! Test 5: coordinates in rank-1, rank-2 and rank-3 arrays
BLOCK
  CALL CheckSame( &
    EncodeVTKDataArray(x=x1, y=x1, z=x1, fmt="ascii"), &
    EncodeVTKDataArray(x=x1, y=x1, z=x1, fmt="ASCII"), &
    "xyz rank1 ascii")
  CALL CheckSame( &
    EncodeVTKDataArray(x=x2, y=x2, z=x2, fmt="ascii"), &
    EncodeVTKDataArray(x=x2, y=x2, z=x2, fmt="ASCII"), &
    "xyz rank2 ascii")
  CALL CheckSame( &
    EncodeVTKDataArray(x=x3, y=x3, z=x3, fmt="binary"), &
    EncodeVTKDataArray(x=x3, y=x3, z=x3, fmt="BINARY"), &
    "xyz rank3 binary")
END BLOCK

CONTAINS

! Both texts must be equal and not empty
SUBROUTINE CheckSame(lower, upper, msg)
  CHARACTER(*), INTENT(IN) :: lower
  !! text for the lower case name
  CHARACTER(*), INTENT(IN) :: upper
  !! text for the upper case name
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check

  CALL OK(LEN(lower) .GT. 0, msg//": text is not empty")
  CALL OK(lower .EQ. upper, msg//": same text as upper case")
END SUBROUTINE CheckSame

END PROGRAM main
