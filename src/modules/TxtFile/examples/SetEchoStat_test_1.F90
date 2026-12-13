!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the echo status of a TxtFile
!
! The echo status is false by default. SetEchoStat changes it and
! GetEchoStat returns it. When the echo status is true, ReadLine
! writes each line it reads to the echo unit (see
! SetEchoUnit_test_1.F90).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default echo status is false
BLOCK
  CALL OK(.NOT. obj%GetEchoStat(), "GetEchoStat: default is false")
END BLOCK

! Test 2: set the echo status to true
BLOCK
  CALL obj%SetEchoStat(math%yes)
  CALL OK(obj%GetEchoStat(), "SetEchoStat: true")
END BLOCK

! Test 3: set the echo status back to false
BLOCK
  CALL obj%SetEchoStat(math%no)
  CALL OK(.NOT. obj%GetEchoStat(), "SetEchoStat: false")
END BLOCK

END PROGRAM main
