!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write an entity that cannot change
!
! Write, WriteNodeBlock and WriteElementBlock do not change the entity.
! They accept an INTENT(IN) argument, so the constant TypeMshEntity can
! be written too.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE mshEntity_Class, ONLY: TypeMshEntity
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./mshEntityWrite_test_2_out.txt"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(mshEntity_) :: ent
TYPE(TxtFile_) :: afile
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

! one node and one triangle
CALL ent%SetIntNodeNumber([5_I4B])
CALL ent%SetNodeCoord(RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP], [3, 1]))
CALL ent%SetElemType(2_I4B)
CALL ent%SetElemNumber([7_I4B])
CALL ent%SetConnectivity(RESHAPE([5_I4B, 6_I4B, 8_I4B], [3, 1]))

CALL afile%Initiate(filename=filename, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL WriteBlocks(ent, afile)
CALL WritePoint(TypeMshEntity, afile)
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=filename, status="OLD", action="READ")
CALL afile%OPEN()
unitNo = afile%GetUnitNo()

! Test 1: node block
BLOCK
  INTEGER(I4B) :: header(4), node
  REAL(DFP) :: xyz(3)

  READ (unitNo, *) header
  READ (unitNo, *) node
  READ (unitNo, *) xyz
  CALL OK(ALL(header .EQ. [0, 0, 0, 1]), "WriteNodeBlock: header")
  CALL OK(node .EQ. 5, "WriteNodeBlock: node number")
  CALL OK(ALL(ABS(xyz - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "WriteNodeBlock: coordinates")
END BLOCK

! Test 2: element block
BLOCK
  INTEGER(I4B) :: header(4), elem(4)

  READ (unitNo, *) header
  READ (unitNo, *) elem
  CALL OK(ALL(header .EQ. [0, 0, 2, 1]), "WriteElementBlock: header")
  CALL OK(ALL(elem .EQ. [7, 5, 6, 8]), "WriteElementBlock: element")
END BLOCK

! Test 3: the constant TypeMshEntity, written as a point
BLOCK
  INTEGER(I4B) :: uid, n
  REAL(DFP) :: xyz(3)

  READ (unitNo, *) uid, xyz, n
  CALL OK(uid .EQ. 0 .AND. n .EQ. 0, "Write: tag and number of tags")
  CALL OK(ALL(ABS(xyz) .LT. tol), "Write: coordinates")
END BLOCK

CALL afile%DEALLOCATE(delete=math%yes)
CALL ent%DEALLOCATE()

CONTAINS

! Writes the blocks of an entity that this routine cannot change
SUBROUTINE WriteBlocks(obj, bfile)
  TYPE(mshEntity_), INTENT(IN) :: obj
  TYPE(TxtFile_), INTENT(INOUT) :: bfile
  CALL obj%WriteNodeBlock(afile=bfile)
  CALL obj%WriteElementBlock(afile=bfile)
END SUBROUTINE WriteBlocks

! Writes the line of a point that this routine cannot change
SUBROUTINE WritePoint(obj, bfile)
  TYPE(mshEntity_), INTENT(IN) :: obj
  TYPE(TxtFile_), INTENT(INOUT) :: bfile
  CALL obj%WRITE(afile=bfile, dim=0_I4B)
END SUBROUTINE WritePoint

END PROGRAM main
