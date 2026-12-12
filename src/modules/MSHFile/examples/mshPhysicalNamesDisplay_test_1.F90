!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display prints nothing for an object that is not initiated
!
! Display prints nothing if the object is not initiated. The test
! writes to a scratch unit and reads it back.
!
! Display is broken for an object filled by Read: the entity table
! uses a format with a signed repeat count, such as `+2(I4,',')`, and
! stops with a runtime error. So the test checks only objects that
! are not initiated: a deallocated object, and an object read from a
! file without a `$PhysicalNames` section.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

! Test 1: a deallocated object writes nothing
BLOCK
  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(256) :: aline, iomsg

  CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%READ(mshFile=mshFile, error=error)
  CALL mshFile%DEALLOCATE()
  CALL obj%DEALLOCATE()

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL obj%Display(msg="empty", unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)", iostat=iostat, iomsg=iomsg) aline
  CLOSE (unitNo)

  CALL OK(iostat .NE. 0, "Display (deallocated): nothing is written")
END BLOCK

! Test 2: a file without $PhysicalNames gives an object that writes
! nothing
BLOCK
  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(256) :: aline, iomsg

  CALL mshFile%Initiate(filename="./meshdata/no_physical_names.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%READ(mshFile=mshFile, error=error)
  CALL mshFile%DEALLOCATE()

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL obj%Display(msg="no groups", unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)", iostat=iostat, iomsg=iomsg) aline
  CLOSE (unitNo)

  CALL OK(iostat .NE. 0, "Display (no section): nothing is written")
END BLOCK

END PROGRAM main
