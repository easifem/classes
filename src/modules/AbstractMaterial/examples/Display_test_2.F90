!> author: Shion Shimizu
! date: 2026-12-18
! summary: Display of a material that is not initiated ends with [END]
!
! In a debug build every routine raises a [START] and an [END]
! information message, also before an early RETURN. Display returns
! early for a material that is not initiated. The test counts the
! information messages of that call: two ([START] and [END]) in a debug
! build, none in a release build. The output goes to a text file.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: nmsg = 2
#else
INTEGER(I4B), PARAMETER :: nmsg = 0
#endif

CHARACTER(*), PARAMETER :: fname = "./Display_test_2_out.txt"
TYPE(TestMaterial_) :: obj
TYPE(TxtFile_) :: afile
INTEGER(I4B) :: ninfo

CALL e%SetQuietMode(math%yes)

CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
CALL afile%OPEN()
ninfo = e%GetCounter(EXCEPTION_INFORMATION)
CALL obj%Display(msg="material", unitNo=afile%GetUnitNo())
ninfo = e%GetCounter(EXCEPTION_INFORMATION) - ninfo
CALL afile%DEALLOCATE(Delete=math%yes)

! Test 1: [START] and [END] in a debug build
CALL OK(ninfo .EQ. nmsg, "not initiated: [START] and [END]")

END PROGRAM main
