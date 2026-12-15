!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The header of a node block holds the dimension of the entity
!
! WriteNodeBlock takes the dimension and the tag of the header line from
! the entity. This test reads a curve, a surface and a volume from a msh
! file, gives each of them one node and writes their node blocks.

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

CHARACTER(*), PARAMETER :: filename = &
                           "./meshdata/mshEntity_no_bounding.msh"
CHARACTER(*), PARAMETER :: outname = "./WriteNodeBlock_test_2_out.txt"
TYPE(mshEntity_) :: ent(3)
TYPE(TxtFile_) :: mshfile, outfile, infile
TYPE(String), ALLOCATABLE :: lines(:)
CHARACTER(256) :: aline
INTEGER(I4B) :: error, tp, tc, ts, tv, ii, header(4)

CALL e%SetQuietMode(math%yes)

! ent(1) is a curve, ent(2) a surface and ent(3) a volume, all with tag 1
CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()
CALL ent(1)%GotoTag(mshFile=mshfile, error=error)
READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv

CALL outfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL outfile%OPEN()
DO ii = 1, 3
  CALL ent(ii)%READ(mshFile=mshfile, dim=ii, error=error)
  CALL ent(ii)%SetIntNodeNumber([ii])
  CALL ent(ii)%SetNodeCoord(RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP], [3, 1]))
  CALL ent(ii)%WriteNodeBlock(afile=outfile)
END DO
CALL mshfile%DEALLOCATE()
CALL outfile%DEALLOCATE()

CALL infile%Initiate(filename=outname, status="OLD", action="READ")
CALL infile%OPEN()
CALL infile%ReadLines(val=lines)

! Test 1: three lines per block
CALL OK(SIZE(lines) .EQ. 9, "WriteNodeBlock: 9 lines in the file")

! Test 2: the header holds dimension, tag, 0 and number of nodes
DO ii = 1, 3
  aline = lines(3 * ii - 2)%chars()
  READ (aline, *) header
  CALL OK(ALL(header .EQ. [ii, 1, 0, 1]), &
          "WriteNodeBlock: header, dim "//ACHAR(48 + ii))
END DO

CALL infile%DEALLOCATE(delete=math%yes)
DO ii = 1, 3
  CALL ent(ii)%DEALLOCATE()
END DO

END PROGRAM main
