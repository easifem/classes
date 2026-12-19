!> author: Shion Shimizu
! date: 2026-12-18
! summary: Display of a solid model shows the plane flags
!
! AbstractSolidMechanicsModelDisplay prints the message, the initiation
! flag, the name and the plane stress and plane strain flags. The
! Display of the children (here LinearElasticModel_, through
! AbstractInfinitesimalStrainModel_) calls it first, then prints its
! own data. The output goes to a file, which the test reads back.
!
! The tests check that:
!
! - the parent routine prints the name and both plane flags,
! - the Display of a child prints the plane flags and the name once.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: &
  AbstractSolidMechanicsModelDisplay
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_1.txt"
TYPE(LinearElasticModel_) :: obj
TYPE(TxtFile_) :: afile

CALL e%SetQuietMode(math%yes)

CALL obj%SetName("steel")
CALL obj%SetElasticParam(youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
CALL obj%SetPlaneStrain(math%yes)

! Test 1: the parent routine
CALL afile%Initiate(filename=outFile, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL AbstractSolidMechanicsModelDisplay(obj=obj, msg="solid", &
                                        unitNo=afile%GetUnitNo())
CALL afile%DEALLOCATE()
CALL OK(CountLines(outFile, "name: steel") .EQ. 1, "parent: name")
CALL OK(CountLines(outFile, "isPlaneStress") .EQ. 1 .AND. &
        CountLines(outFile, "isPlaneStrain") .EQ. 1, "parent: plane flags")

! Test 2: the Display of the child calls the parent
CALL afile%Initiate(filename=outFile, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL obj%Display(msg="solid", unitNo=afile%GetUnitNo())
CALL afile%DEALLOCATE()
CALL OK(CountLines(outFile, "isPlaneStress") .EQ. 1 .AND. &
        CountLines(outFile, "isPlaneStrain") .EQ. 1, "child: plane flags")
CALL OK(CountLines(outFile, "name: steel") .EQ. 1, "child: name once")
CALL OK(CountLines(outFile, "shearModulus") .GE. 1, "child: own data")

CALL obj%DEALLOCATE()

CALL afile%Initiate(filename=outFile, status="OLD", action="READ")
CALL afile%DEALLOCATE(Delete=math%yes)

CONTAINS

! Number of lines of the file that contain substr
FUNCTION CountLines(filename, substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, substr
  INTEGER(I4B) :: ans

  TYPE(TxtFile_) :: infile
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  CALL infile%Initiate(filename=filename, status="OLD", action="READ")
  CALL infile%OPEN()
  CALL infile%READ(val=lines)
  CALL infile%DEALLOCATE()

  ans = 0
  IF (.NOT. ALLOCATED(lines)) RETURN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), substr) .GT. 0) ans = ans + 1
  END DO
END FUNCTION CountLines

END PROGRAM main
