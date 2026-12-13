!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the node block of an entity
!
! WriteNodeBlock writes the nodes of an entity as a block of the
! $Nodes section of a msh 4.1 file. The first line holds the entity
! dimension, the entity tag, 0 (not parametric) and the number of
! nodes. Then come the node numbers, one per line, and the x, y, z
! coordinates, one node per line. Set the nodes with
! SetIntNodeNumber and SetNodeCoord (three rows) first.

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

CHARACTER(*), PARAMETER :: outname = "./WriteNodeBlock_test_1_out.txt"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(mshEntity_) :: obj, empty
TYPE(TxtFile_) :: outfile, infile
TYPE(String), ALLOCATABLE :: lines(:)
CHARACTER(256) :: aline

CALL e%SetQuietMode(math%yes)

CALL obj%SetIntNodeNumber([5, 6])
CALL obj%SetNodeCoord(RESHAPE([0.5_DFP, 1.0_DFP, 1.5_DFP, &
                               2.0_DFP, 2.5_DFP, 3.0_DFP], [3, 2]))

CALL outfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL outfile%OPEN()
CALL obj%WriteNodeBlock(afile=outfile, dim=0)
CALL empty%WriteNodeBlock(afile=outfile, dim=0)
CALL outfile%DEALLOCATE()

CALL infile%Initiate(filename=outname, status="OLD", action="READ")
CALL infile%OPEN()
CALL infile%ReadLines(val=lines)

! Test 1: number of lines
BLOCK
  CALL OK(SIZE(lines) .EQ. 6, "WriteNodeBlock: 6 lines in the file")
END BLOCK

! Test 2: header line of the block
BLOCK
  INTEGER(I4B) :: header(4)

  ! header(1) comes from the entity, not from the dim argument
  aline = lines(1)%chars()
  READ (aline, *) header
  CALL OK(ALL(header(2:4) .EQ. [0, 0, 2]), "WriteNodeBlock: header")
END BLOCK

! Test 3: node numbers
BLOCK
  INTEGER(I4B) :: n1, n2

  aline = lines(2)%chars()
  READ (aline, *) n1
  aline = lines(3)%chars()
  READ (aline, *) n2
  CALL OK(n1 .EQ. 5 .AND. n2 .EQ. 6, "WriteNodeBlock: node numbers")
END BLOCK

! Test 4: node coordinates
BLOCK
  REAL(DFP) :: xij(3, 2)

  aline = lines(4)%chars()
  READ (aline, *) xij(:, 1)
  aline = lines(5)%chars()
  READ (aline, *) xij(:, 2)
  CALL OK(ALL(ABS(xij(:, 1) - [0.5_DFP, 1.0_DFP, 1.5_DFP]) .LT. tol), &
          "WriteNodeBlock: coordinates of node 5")
  CALL OK(ALL(ABS(xij(:, 2) - [2.0_DFP, 2.5_DFP, 3.0_DFP]) .LT. tol), &
          "WriteNodeBlock: coordinates of node 6")
END BLOCK

! Test 5: an entity without nodes writes only a header with 0 nodes
BLOCK
  INTEGER(I4B) :: header(4)

  aline = lines(6)%chars()
  READ (aline, *) header
  CALL OK(header(4) .EQ. 0, "WriteNodeBlock: empty entity, 0 nodes")
END BLOCK

CALL infile%DEALLOCATE(delete=math%yes)
CALL obj%DEALLOCATE()

END PROGRAM main
