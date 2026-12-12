!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write point, curve, surface and volume entity lines
!
! Write prints one entity line of the $Entities section. The dim
! argument gives the kind of entity: 0 point, 1 curve, 2 surface,
! 3 volume. The test reads five entities from a msh file, writes them
! to a new file, and reads that file back with Read. The entities read
! back must equal the ones written.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/mshEntity_data_1.msh"
CHARACTER(*), PARAMETER :: outname = "./mshEntityWrite_test_1_out.txt"
INTEGER(I4B), PARAMETER :: dims(5) = [0, 0, 1, 2, 3]
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(mshEntity_) :: ent(5), ent2(5), empty
TYPE(TxtFile_) :: mshfile, outfile, infile
TYPE(String), ALLOCATABLE :: lines(:)
INTEGER(I4B) :: error, tp, tc, ts, tv, ii

CALL e%SetQuietMode(math%yes)

! read two points, one curve, one surface and one volume
CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()
CALL ent(1)%GotoTag(mshFile=mshfile, error=error)
READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv
DO ii = 1, 5
  CALL ent(ii)%READ(mshFile=mshfile, dim=dims(ii), readTag=.FALSE., &
                    error=error)
END DO
CALL mshfile%DEALLOCATE()

! write them, then a point without data, which writes "0 0 0 0 0"
CALL outfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL outfile%OPEN()
DO ii = 1, 5
  CALL ent(ii)%WRITE(afile=outfile, dim=dims(ii))
END DO
CALL empty%WRITE(afile=outfile, dim=0)
! dim outside 0 to 3 writes nothing
CALL ent(1)%WRITE(afile=outfile, dim=4)
CALL outfile%DEALLOCATE()

! Test 1: one line per call, none for dim=4
BLOCK
  CALL infile%Initiate(filename=outname, status="OLD", action="READ")
  CALL infile%OPEN()
  CALL infile%ReadLines(val=lines)
  CALL OK(SIZE(lines) .EQ. 6, "Write: 6 lines in the file")
  CALL infile%DEALLOCATE()
END BLOCK

! read the written lines back
CALL infile%Initiate(filename=outname, status="OLD", action="READ")
CALL infile%OPEN()
DO ii = 1, 5
  CALL ent2(ii)%READ(mshFile=infile, dim=dims(ii), readTag=.FALSE., &
                     error=error)
END DO

! Test 2: point entities keep tag, coordinates and physical tags
BLOCK
  INTEGER(I4B) :: jj

  DO jj = 1, 2
    CALL OK(ent2(jj)%GetUid() .EQ. ent(jj)%GetUid(), "Write point: uid")
    CALL OK(ent2(jj)%GetXiDim() .EQ. 0, "Write point: xiDim")
    CALL OK(ABS(ent2(jj)%GetX() - ent(jj)%GetX()) .LT. tol, &
            "Write point: x")
    CALL OK(ABS(ent2(jj)%GetY() - ent(jj)%GetY()) .LT. tol, &
            "Write point: y")
    CALL OK(ABS(ent2(jj)%GetZ() - ent(jj)%GetZ()) .LT. tol, &
            "Write point: z")
    CALL OK(ent2(jj)%GetTotalPhysicalTags() .EQ. &
            ent(jj)%GetTotalPhysicalTags(), &
            "Write point: number of physical tags")
    CALL OK(ALL(ent2(jj)%GetPhysicalTag() .EQ. &
                ent(jj)%GetPhysicalTag()), &
            "Write point: physical tags")
  END DO
END BLOCK

! Test 3: curve, surface and volume keep box, tags and bounding entities
BLOCK
  INTEGER(I4B) :: jj

  DO jj = 3, 5
    CALL OK(ent2(jj)%GetUid() .EQ. ent(jj)%GetUid(), &
            "Write dim "//ACHAR(48 + dims(jj))//": uid")
    CALL OK(ent2(jj)%GetXiDim() .EQ. dims(jj), &
            "Write dim "//ACHAR(48 + dims(jj))//": xiDim")
    CALL OK(ABS(ent2(jj)%GetMinX() - ent(jj)%GetMinX()) .LT. tol .AND. &
            ABS(ent2(jj)%GetMinY() - ent(jj)%GetMinY()) .LT. tol .AND. &
            ABS(ent2(jj)%GetMinZ() - ent(jj)%GetMinZ()) .LT. tol, &
            "Write dim "//ACHAR(48 + dims(jj))//": min corner")
    CALL OK(ABS(ent2(jj)%GetMaxX() - ent(jj)%GetMaxX()) .LT. tol .AND. &
            ABS(ent2(jj)%GetMaxY() - ent(jj)%GetMaxY()) .LT. tol .AND. &
            ABS(ent2(jj)%GetMaxZ() - ent(jj)%GetMaxZ()) .LT. tol, &
            "Write dim "//ACHAR(48 + dims(jj))//": max corner")
    CALL OK(ent2(jj)%GetTotalPhysicalTags() .EQ. &
            ent(jj)%GetTotalPhysicalTags(), &
            "Write dim "//ACHAR(48 + dims(jj))//": number of physical tags")
    CALL OK(ALL(ent2(jj)%GetPhysicalTag() .EQ. &
                ent(jj)%GetPhysicalTag()), &
            "Write dim "//ACHAR(48 + dims(jj))//": physical tags")
    CALL OK(ent2(jj)%GetTotalBoundingTags() .EQ. &
            ent(jj)%GetTotalBoundingTags(), &
            "Write dim "//ACHAR(48 + dims(jj))//": number of bounding tags")
    CALL OK(ALL(ent2(jj)%GetBoundingEntity() .EQ. &
                ent(jj)%GetBoundingEntity()), &
            "Write dim "//ACHAR(48 + dims(jj))//": bounding entities")
  END DO
END BLOCK

! Test 4: an empty point writes tag 0, origin and no physical tags
BLOCK
  TYPE(mshEntity_) :: pt

  CALL pt%READ(mshFile=infile, dim=0, readTag=.FALSE., error=error)
  CALL OK(pt%GetUid() .EQ. 0, "Write empty point: uid")
  CALL OK(ABS(pt%GetX()) + ABS(pt%GetY()) + ABS(pt%GetZ()) .LT. tol, &
          "Write empty point: coordinates")
  CALL OK(pt%GetTotalPhysicalTags() .EQ. 0, &
          "Write empty point: no physical tags")
  CALL pt%DEALLOCATE()
END BLOCK

CALL infile%DEALLOCATE(delete=math%yes)

END PROGRAM main
