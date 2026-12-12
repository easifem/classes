!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the echo status of an input file
!
! The tests check that GetEchoStat returns:
!
! - .FALSE. for a new object,
! - the value given to SetEchoStat.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE InputFile_Class, ONLY: InputFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(InputFile_) :: infile

CALL e%SetQuietMode(math%yes)

! Test 1: default value
BLOCK
  CALL OK(.NOT. infile%GetEchoStat(), "GetEchoStat: default FALSE")
END BLOCK

! Test 2: value set by SetEchoStat
BLOCK
  CALL infile%SetEchoStat(math%yes)
  CALL OK(infile%GetEchoStat(), "GetEchoStat: TRUE")
  CALL infile%SetEchoStat(math%no)
  CALL OK(.NOT. infile%GetEchoStat(), "GetEchoStat: FALSE")
END BLOCK

END PROGRAM main
