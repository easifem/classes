!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read point, curve, surface and volume entities
!
! Read reads one entity line of the $Entities section. The dim
! argument gives the kind of entity: 0 point, 1 curve, 2 surface,
! 3 volume. With readTag=.FALSE., Read starts at the current line,
! so first call GotoTag and read the line with the entity counts.
! The getters return the values read.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/mshEntity_data_1.msh"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(mshEntity_) :: points(2), curve, surface, volume
TYPE(TxtFile_) :: mshfile
INTEGER(I4B) :: error, tp, tc, ts, tv

CALL e%SetQuietMode(math%yes)

CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()
CALL points(1)%GotoTag(mshFile=mshfile, error=error)
READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv

CALL points(1)%READ(mshFile=mshfile, dim=0, readTag=.FALSE., &
                    error=error)
CALL points(2)%READ(mshFile=mshfile, dim=0, readTag=.FALSE., &
                    error=error)
CALL curve%READ(mshFile=mshfile, dim=1, readTag=.FALSE., error=error)
CALL surface%READ(mshFile=mshfile, dim=2, readTag=.FALSE., &
                  error=error)
CALL volume%READ(mshFile=mshfile, dim=3, readTag=.FALSE., error=error)

! Test 1: point entity with one physical tag
BLOCK
  CALL OK(points(1)%GetUid() .EQ. 1, "Read point: uid")
  CALL OK(points(1)%GetXiDim() .EQ. 0, "Read point: xiDim")
  CALL OK(ABS(points(1)%GetX() - 0.5_DFP) .LT. tol, "Read point: x")
  CALL OK(ABS(points(1)%GetY() - 1.5_DFP) .LT. tol, "Read point: y")
  CALL OK(ABS(points(1)%GetZ() - 2.5_DFP) .LT. tol, "Read point: z")
  CALL OK(points(1)%GetTotalPhysicalTags() .EQ. 1, &
          "Read point: one physical tag")
  CALL OK(ALL(points(1)%GetPhysicalTag() .EQ. [10]), &
          "Read point: physical tag")
  CALL OK(points(1)%GetTotalBoundingTags() .EQ. 0, &
          "Read point: no bounding tags")
END BLOCK

! Test 2: point entity without physical tags
BLOCK
  CALL OK(points(2)%GetUid() .EQ. 2, "Read point 2: uid")
  CALL OK(ABS(points(2)%GetX() - 1.0_DFP) .LT. tol, "Read point 2: x")
  CALL OK(points(2)%GetTotalPhysicalTags() .EQ. 0, &
          "Read point 2: no physical tags")
  CALL OK(SIZE(points(2)%GetPhysicalTag()) .EQ. 0, &
          "Read point 2: GetPhysicalTag is empty")
END BLOCK

! Test 3: curve entity, bounding box and bounding points
BLOCK
  CALL OK(curve%GetUid() .EQ. 1, "Read curve: uid")
  CALL OK(curve%GetXiDim() .EQ. 1, "Read curve: xiDim")
  CALL OK(ABS(curve%GetMinX() - 0.5_DFP) .LT. tol, "Read curve: minX")
  CALL OK(ABS(curve%GetMinY()) .LT. tol, "Read curve: minY")
  CALL OK(ABS(curve%GetMinZ()) .LT. tol, "Read curve: minZ")
  CALL OK(ABS(curve%GetMaxX() - 1.5_DFP) .LT. tol, "Read curve: maxX")
  CALL OK(ABS(curve%GetMaxY() - 0.25_DFP) .LT. tol, "Read curve: maxY")
  CALL OK(ABS(curve%GetMaxZ()) .LT. tol, "Read curve: maxZ")
  CALL OK(ALL(curve%GetPhysicalTag() .EQ. [20]), &
          "Read curve: physical tag")
  CALL OK(curve%GetTotalBoundingTags() .EQ. 2, &
          "Read curve: two bounding points")
  CALL OK(ALL(curve%GetBoundingEntity() .EQ. [1, -2]), &
          "Read curve: bounding points")
END BLOCK

! Test 4: surface entity
BLOCK
  CALL OK(error .EQ. 0, "Read: error is zero")
  CALL OK(surface%GetUid() .EQ. 1, "Read surface: uid")
  CALL OK(surface%GetXiDim() .EQ. 2, "Read surface: xiDim")
  CALL OK(ABS(surface%GetMaxY() - 1.0_DFP) .LT. tol, &
          "Read surface: maxY")
  CALL OK(ALL(surface%GetPhysicalTag() .EQ. [30]), &
          "Read surface: physical tag")
  CALL OK(ALL(surface%GetBoundingEntity() .EQ. [1, 2, 3, -4]), &
          "Read surface: bounding curves")
END BLOCK

! Test 5: volume entity with two physical tags
BLOCK
  CALL OK(volume%GetUid() .EQ. 1, "Read volume: uid")
  CALL OK(volume%GetXiDim() .EQ. 3, "Read volume: xiDim")
  CALL OK(ABS(volume%GetMaxZ() - 3.0_DFP) .LT. tol, &
          "Read volume: maxZ")
  CALL OK(ALL(volume%GetPhysicalTag() .EQ. [40, 41]), &
          "Read volume: physical tags")
  CALL OK(volume%GetTotalBoundingTags() .EQ. 6, &
          "Read volume: six bounding surfaces")
  CALL OK(ALL(volume%GetBoundingEntity() .EQ. [1, 2, 3, 4, 5, 6]), &
          "Read volume: bounding surfaces")
END BLOCK

CALL mshfile%DEALLOCATE()
CALL points(1)%DEALLOCATE()
CALL points(2)%DEALLOCATE()
CALL curve%DEALLOCATE()
CALL surface%DEALLOCATE()
CALL volume%DEALLOCATE()

END PROGRAM main
