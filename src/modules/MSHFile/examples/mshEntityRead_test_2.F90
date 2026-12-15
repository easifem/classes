!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read entities with many tags, and lines that are too short
!
! The number of physical tags and bounding entities has no limit. This
! test writes a file with 300 physical tags and 250 bounding entities
! per line and reads it back. A line that is too short gives a negative
! error and leaves the entity unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./mshEntityRead_test_2_out.txt"
CHARACTER(*), PARAMETER :: fmt = "(*(I0, 1X))"
INTEGER(I4B), PARAMETER :: nTags = 300, nBounds = 250
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(mshEntity_) :: point, curve, surface, volume
TYPE(TxtFile_) :: mshfile
INTEGER(I4B) :: tags(nTags), bounds(nBounds), ii, unitNo, error

CALL e%SetQuietMode(math%yes)

tags = [(1000_I4B + ii, ii=1, nTags)]
bounds = [(-2000_I4B - ii, ii=1, nBounds)]

! Write one line per entity, then four lines that are too short
CALL mshfile%Initiate(filename=filename, status="REPLACE", &
                      action="WRITE")
CALL mshfile%OPEN()
unitNo = mshfile%GetUnitNo()
WRITE (unitNo, fmt) 7, 1, 2, 3, nTags, tags
DO ii = 1, 3
  WRITE (unitNo, fmt) ii, 0, 0, 0, 1, 2, 3, nTags, tags, nBounds, bounds
END DO
WRITE (unitNo, "(A)") "8 1 2"
WRITE (unitNo, "(A)") "8 1 2 3 2 10"
WRITE (unitNo, "(A)") "8 0 0 0 1 1 1 1 10"
WRITE (unitNo, "(A)") "8 0 0 0 1 1 1 1 10 3 1 2"
CALL mshfile%DEALLOCATE()

CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()

! Test 1: point with 300 physical tags
BLOCK
  CALL point%READ(mshFile=mshfile, dim=0, readTag=.FALSE., error=error)
  CALL OK(error .EQ. 0, "Read point: error is 0")
  CALL OK(point%GetUid() .EQ. 7, "Read point: uid")
  CALL OK(ABS(point%GetZ() - 3.0_DFP) .LT. tol, "Read point: z")
  CALL OK(point%GetTotalPhysicalTags() .EQ. nTags, &
          "Read point: number of physical tags")
  CALL OK(ALL(point%GetPhysicalTag() .EQ. tags), &
          "Read point: physical tags")
END BLOCK

! Test 2: curve, surface and volume with many tags
BLOCK
  CALL curve%READ(mshFile=mshfile, dim=1, readTag=.FALSE., error=error)
  CALL CheckEntity(curve, 1_I4B, "Read curve: ")
  CALL surface%READ(mshFile=mshfile, dim=2, readTag=.FALSE., &
                    error=error)
  CALL CheckEntity(surface, 2_I4B, "Read surface: ")
  CALL volume%READ(mshFile=mshfile, dim=3, readTag=.FALSE., error=error)
  CALL CheckEntity(volume, 3_I4B, "Read volume: ")
END BLOCK

! Test 3: short lines give an error and leave the entity unchanged
BLOCK
  CALL e%SetStopOnError(math%no)

  CALL point%READ(mshFile=mshfile, dim=0, readTag=.FALSE., error=error)
  CALL OK(error .EQ. -1, "Read point: coordinates are missing")
  CALL point%READ(mshFile=mshfile, dim=0, readTag=.FALSE., error=error)
  CALL OK(error .EQ. -2, "Read point: a physical tag is missing")
  CALL OK(point%GetUid() .EQ. 7, "Read point: uid is unchanged")

  CALL curve%READ(mshFile=mshfile, dim=1, readTag=.FALSE., error=error)
  CALL OK(error .EQ. -3, "Read curve: number of points is missing")
  CALL curve%READ(mshFile=mshfile, dim=1, readTag=.FALSE., error=error)
  CALL OK(error .EQ. -3, "Read curve: a bounding point is missing")
  CALL OK(curve%GetUid() .EQ. 1, "Read curve: uid is unchanged")

  CALL e%SetStopOnError(math%yes)
END BLOCK

CALL mshfile%DEALLOCATE(delete=math%yes)
CALL point%DEALLOCATE()
CALL curve%DEALLOCATE()
CALL surface%DEALLOCATE()
CALL volume%DEALLOCATE()

CONTAINS

! Checks an entity of dimension dim that was read from the file
SUBROUTINE CheckEntity(obj, dim, label)
  TYPE(mshEntity_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: dim
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(error .EQ. 0, label//"error is 0")
  CALL OK(obj%GetUid() .EQ. dim, label//"uid")
  CALL OK(obj%GetXiDim() .EQ. dim, label//"xiDim")
  CALL OK(ABS(obj%GetMaxZ() - 3.0_DFP) .LT. tol, label//"maxZ")
  CALL OK(obj%GetTotalPhysicalTags() .EQ. nTags, &
          label//"number of physical tags")
  CALL OK(ALL(obj%GetPhysicalTag() .EQ. tags), label//"physical tags")
  CALL OK(obj%GetTotalBoundingTags() .EQ. nBounds, &
          label//"number of bounding entities")
  CALL OK(ALL(obj%GetBoundingEntity() .EQ. bounds), &
          label//"bounding entities")
END SUBROUTINE CheckEntity

END PROGRAM main
