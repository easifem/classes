!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Create, compare and copy EdgeData_
!
! EdgeData_ holds the two nodes of an edge and the edge id. The mesh
! stores the edges in a binary tree of EdgeData_ to number them.
! Initiate (or the assignment from an array) sets the two nodes.
! EdgeData_Pointer allocates a new edge with the given nodes.
! EdgeData_eq compares both nodes; EdgeData_lt compares the first node.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE EdgeData_Class, ONLY: ASSIGNMENT(=)
  USE EdgeData_Class, ONLY: EdgeData_
  USE EdgeData_Class, ONLY: EdgeData_Copy
  USE EdgeData_Class, ONLY: EdgeData_Deallocate
  USE EdgeData_Class, ONLY: EdgeData_eq
  USE EdgeData_Class, ONLY: EdgeData_lt
  USE EdgeData_Class, ONLY: EdgeData_Pointer
  USE EdgeData_Class, ONLY: EdgeData_SetID
  USE EdgeData_Class, ONLY: Initiate
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(EdgeData_) :: obj1, obj2, obj3

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: Initiate and assignment set the nodes
  BLOCK
    CALL Initiate(obj1, [1_I4B, 5_I4B])
    obj2 = [1_I4B, 7_I4B]
    CALL OK(ALL(obj1%VALUE .EQ. [1, 5]), "Initiate")
    CALL OK(ALL(obj2%VALUE .EQ. [1, 7]), "ASSIGNMENT(=)")
  END BLOCK

  ! Test 2: eq compares both nodes, lt the first node
  BLOCK
    CALL OK(.NOT. EdgeData_eq(obj1, obj2), "eq: other second node")
    obj3 = [1_I4B, 5_I4B]
    CALL OK(EdgeData_eq(obj1, obj3), "eq: same nodes")
    obj3 = [2_I4B, 3_I4B]
    CALL OK(EdgeData_lt(obj1, obj3), "lt: 1 < 2")
    CALL OK(.NOT. EdgeData_lt(obj3, obj1), "lt: not 2 < 1")
  END BLOCK

  ! Test 3: SetID, Copy and Deallocate
  BLOCK
    CALL EdgeData_SetID(obj1, 4_I4B)
    CALL OK(obj1%id .EQ. 4_I4B, "SetID")
    CALL EdgeData_Copy(obj1=obj3, obj2=obj1)
    CALL OK(ALL(obj3%VALUE .EQ. [1, 5]) .AND. obj3%id .EQ. 4_I4B, &
            "Copy")
    CALL EdgeData_Deallocate(obj3)
    CALL OK(ALL(obj3%VALUE .EQ. 0) .AND. obj3%id .EQ. 0_I4B, &
            "Deallocate")
  END BLOCK

  ! Test 4: Pointer allocates a new edge
  BLOCK
    TYPE(EdgeData_), POINTER :: ptr
    LOGICAL(LGT) :: isok
    ptr => EdgeData_Pointer([5_I4B, 9_I4B])
    isok = ASSOCIATED(ptr)
    CALL OK(isok, "Pointer: associated")
    IF (isok) THEN
      CALL OK(ALL(ptr%VALUE .EQ. [5, 9]) .AND. ptr%id .EQ. 0_I4B, &
              "Pointer: values")
      DEALLOCATE (ptr)
    END IF
  END BLOCK

END PROGRAM main
