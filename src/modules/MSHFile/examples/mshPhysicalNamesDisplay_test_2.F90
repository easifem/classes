!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display the physical groups read from a msh file
!
! Display prints two tables. The first has one row per group with its
! dimension, tag, name and counts. The second lists the entity tags of
! each group; the last column is empty for a group without entities.
! The test writes to a scratch unit and looks for the rows.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error, unitNo

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: no group has entities
BLOCK
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE", &
        FORM="FORMATTED")
  CALL obj%Display(msg="physical names", unitNo=unitNo)

  CALL OK(HasLine("physical names"), "Display: message")
  CALL OK(HasLine("| 1 | 0 | 1 | corner | 0 | 0 |"), &
          "Display: first table, corner")
  CALL OK(HasLine("| 1 | corner |  |"), &
          "Display: corner has no entities")
  CALL OK(HasLine("| 6 | solid |  |"), &
          "Display: solid has no entities")
  CLOSE (unitNo)
END BLOCK

! Test 2: groups with one, two and no entities
BLOCK
  CALL obj%AppendEntities(indx=1_I4B, entityTag=[12345_I4B])
  CALL obj%AppendEntities(indx=2_I4B, entityTag=[10_I4B, 11_I4B])

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE", &
        FORM="FORMATTED")
  CALL obj%Display(msg="physical names", unitNo=unitNo)

  CALL OK(HasLine("| 1 | corner | 12345 |"), "Display: one entity")
  CALL OK(HasLine("| 2 | bottom | 10, 11 |"), "Display: two entities")
  CALL OK(HasLine("| 3 | top |  |"), "Display: no entities")
  CLOSE (unitNo)
END BLOCK

! Test 3: entities added one by one, as MSHFile does
BLOCK
  CALL obj%AppendEntities(indx=3_I4B, entityTag=[1_I4B])
  CALL obj%AppendEntities(indx=3_I4B, entityTag=[2_I4B])
  CALL obj%AppendEntities(indx=3_I4B, entityTag=[3_I4B])

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE", &
        FORM="FORMATTED")
  CALL obj%Display(msg="physical names", unitNo=unitNo)

  CALL OK(HasLine("| 3 | top | 1, 2, 3 |"), "Display: three entities")
  CLOSE (unitNo)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns true if a line of unitNo is equal to text
FUNCTION HasLine(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: iostat
  CHARACTER(256) :: aline, iomsg

  ans = .FALSE.
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    ans = TRIM(aline) .EQ. text
    IF (ans) EXIT readLoop
  END DO readLoop
END FUNCTION HasLine

END PROGRAM main
