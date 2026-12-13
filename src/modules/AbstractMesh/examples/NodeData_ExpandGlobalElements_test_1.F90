!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Grow the element and node lists of NodeData_ one by one
!
! NodeData_ExpandGlobalElements adds one global element to a node.
! The list grows in chunks. Call it with finished=.TRUE. to cut the
! list to its true size n. NodeData_ExpandGlobalNodes does the same for
! the global nodes. NodeData_GetPointerToGlobalElements returns a
! pointer to the element list.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE NodeData_Class, ONLY: NodeData_
  USE NodeData_Class, ONLY: NodeData_Deallocate
  USE NodeData_Class, ONLY: NodeData_ExpandGlobalElements
  USE NodeData_Class, ONLY: NodeData_ExpandGlobalNodes
  USE NodeData_Class, ONLY: NodeData_GetGlobalElements
  USE NodeData_Class, ONLY: NodeData_GetGlobalNodes
  USE NodeData_Class, ONLY: NodeData_GetPointerToGlobalElements
  USE NodeData_Class, ONLY: NodeData_GetTotalGlobalElements
  USE NodeData_Class, ONLY: NodeData_GetTotalGlobalNodes
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(NodeData_), TARGET :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: add three elements in chunks of 2, then finish
  BLOCK
    INTEGER(I4B) :: n, ii, buf(8), tsize
    n = 0
    DO ii = 1, 3
      CALL NodeData_ExpandGlobalElements(obj=obj, n=n, chunk_size=2_I4B, &
                                         val=10_I4B * ii)
    END DO
    CALL OK(n .EQ. 3_I4B, "ExpandGlobalElements: n")
    CALL OK(NodeData_GetTotalGlobalElements(obj) .EQ. 4_I4B, &
            "ExpandGlobalElements: chunk size before finish")

    CALL NodeData_ExpandGlobalElements(obj=obj, n=n, chunk_size=2_I4B, &
                                       finished=.TRUE._LGT)
    CALL OK(NodeData_GetTotalGlobalElements(obj) .EQ. 3_I4B, &
            "ExpandGlobalElements: size after finish")
    CALL NodeData_GetGlobalElements(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [10, 20, 30]), &
            "ExpandGlobalElements: values")
  END BLOCK

  ! Test 2: add two global nodes, then finish
  BLOCK
    INTEGER(I4B) :: n, buf(8), tsize
    n = 0
    CALL NodeData_ExpandGlobalNodes(obj=obj, n=n, chunk_size=4_I4B, &
                                    val=7_I4B)
    CALL NodeData_ExpandGlobalNodes(obj=obj, n=n, chunk_size=4_I4B, &
                                    val=8_I4B)
    CALL NodeData_ExpandGlobalNodes(obj=obj, n=n, chunk_size=4_I4B, &
                                    finished=.TRUE._LGT)
    CALL OK(NodeData_GetTotalGlobalNodes(obj) .EQ. 2_I4B, &
            "ExpandGlobalNodes: size")
    CALL NodeData_GetGlobalNodes(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [7, 8]), "ExpandGlobalNodes: values")
  END BLOCK

  ! Test 3: pointer to the element list
  BLOCK
    INTEGER(I4B), POINTER :: ptr(:)
    ptr => NodeData_GetPointerToGlobalElements(obj)
    CALL OK(SIZE(ptr) .EQ. 3_I4B, "GetPointerToGlobalElements: size")
    CALL OK(ALL(ptr .EQ. [10, 20, 30]), &
            "GetPointerToGlobalElements: values")
    NULLIFY (ptr)
  END BLOCK

  CALL NodeData_Deallocate(obj)
END PROGRAM main
