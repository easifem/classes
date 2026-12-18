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
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_1.txt"
TYPE(LinearElasticModel_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

CALL obj%SetName("steel")
CALL obj%SetElasticParam(youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
CALL obj%SetPlaneStrain(math%yes)

! Test 1: the parent routine
OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
CALL AbstractSolidMechanicsModelDisplay(obj=obj, msg="solid", &
                                        unitNo=unitNo)
CLOSE (unitNo)
CALL OK(CountLines(outFile, "name: steel") .EQ. 1, "parent: name")
CALL OK(CountLines(outFile, "isPlaneStress") .EQ. 1 .AND. &
        CountLines(outFile, "isPlaneStrain") .EQ. 1, "parent: plane flags")

! Test 2: the Display of the child calls the parent
OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
CALL obj%Display(msg="solid", unitNo=unitNo)
CLOSE (unitNo)
CALL OK(CountLines(outFile, "isPlaneStress") .EQ. 1 .AND. &
        CountLines(outFile, "isPlaneStrain") .EQ. 1, "child: plane flags")
CALL OK(CountLines(outFile, "name: steel") .EQ. 1, "child: name once")
CALL OK(CountLines(outFile, "shearModulus") .GE. 1, "child: own data")

CALL obj%DEALLOCATE()

OPEN (newunit=unitNo, file=outFile, status="old", action="readwrite")
CLOSE (unitNo, status="delete")

CONTAINS

! Number of lines of the file that contain substr
FUNCTION CountLines(filename, substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, substr
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = 0
  OPEN (newunit=iunit, file=filename, status="old", action="read")
  read_loop: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT read_loop
    IF (INDEX(line, substr) .GT. 0) ans = ans + 1
  END DO read_loop
  CLOSE (iunit)
END FUNCTION CountLines

END PROGRAM main
