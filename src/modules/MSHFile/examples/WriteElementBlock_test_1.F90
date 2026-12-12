!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the element block of an entity
!
! WriteElementBlock writes the elements of an entity as a block of
! the $Elements section of a msh 4.1 file. The first line holds the
! entity dimension, the entity tag, the element type and the number
! of elements. Then each line holds an element number and its
! connectivity. Set the elements with SetElemType, SetElemNumber and
! SetConnectivity first. An entity without elements writes nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outname = &
                           "./WriteElementBlock_test_1_out.txt"
TYPE(mshEntity_) :: obj, empty
TYPE(TxtFile_) :: outfile, infile
TYPE(String), ALLOCATABLE :: lines(:)
CHARACTER(256) :: aline

CALL e%SetQuietMode(math%yes)

! two 2-node line elements (gmsh element type 1)
CALL obj%SetElemType(1)
CALL obj%SetElemNumber([7, 8])
CALL obj%SetConnectivity(RESHAPE([1, 2, 2, 3], [2, 2]))

CALL outfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL outfile%OPEN()
CALL empty%WriteElementBlock(afile=outfile, dim=1)
CALL obj%WriteElementBlock(afile=outfile, dim=1)
CALL outfile%DEALLOCATE()

CALL infile%Initiate(filename=outname, status="OLD", action="READ")
CALL infile%OPEN()
CALL infile%ReadLines(val=lines)

! Test 1: the empty entity writes no line
BLOCK
  CALL OK(SIZE(lines) .EQ. 3, "WriteElementBlock: 3 lines in the file")
END BLOCK

! Test 2: header line of the block
BLOCK
  INTEGER(I4B) :: header(4)

  ! header(1) comes from the entity, not from the dim argument
  aline = lines(1)%chars()
  READ (aline, *) header
  CALL OK(ALL(header(2:4) .EQ. [0, 1, 2]), &
          "WriteElementBlock: header")
END BLOCK

! Test 3: element number and connectivity
BLOCK
  INTEGER(I4B) :: row(3)

  aline = lines(2)%chars()
  READ (aline, *) row
  CALL OK(ALL(row .EQ. [7, 1, 2]), "WriteElementBlock: element 7")
  aline = lines(3)%chars()
  READ (aline, *) row
  CALL OK(ALL(row .EQ. [8, 2, 3]), "WriteElementBlock: element 8")
END BLOCK

CALL infile%DEALLOCATE(delete=math%yes)
CALL obj%DEALLOCATE()

END PROGRAM main
