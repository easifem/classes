!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Create, compare and copy FaceData_
!
! FaceData_ holds up to four nodes of a face and the face id. The mesh
! stores the faces in a binary tree of FaceData_ to number them.
! Initiate (or the assignment from an array) sets the first SIZE(value)
! nodes; the others keep their value (0 by default). A triangle face
! therefore has 0 as its fourth node. FaceData_Pointer allocates a new
! face. FaceData_eq compares all four nodes; FaceData_lt compares the
! first node.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FaceData_Class, ONLY: ASSIGNMENT(=)
  USE FaceData_Class, ONLY: FaceData_
  USE FaceData_Class, ONLY: FaceData_Copy
  USE FaceData_Class, ONLY: FaceData_Deallocate
  USE FaceData_Class, ONLY: FaceData_eq
  USE FaceData_Class, ONLY: FaceData_lt
  USE FaceData_Class, ONLY: FaceData_Pointer
  USE FaceData_Class, ONLY: FaceData_SetID
  USE FaceData_Class, ONLY: Initiate
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(FaceData_) :: obj1, obj2, obj3

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: Initiate with four nodes, assignment with three
  BLOCK
    CALL Initiate(obj1, [9, 10, 12, 11])
    obj2 = [1, 2, 3]
    CALL OK(ALL(obj1%VALUE .EQ. [9, 10, 12, 11]), "Initiate")
    CALL OK(ALL(obj2%VALUE .EQ. [1, 2, 3, 0]), &
            "ASSIGNMENT(=): triangle face")
  END BLOCK

  ! Test 2: eq compares all nodes, lt the first node
  BLOCK
    obj3 = [9, 10, 12, 11]
    CALL OK(FaceData_eq(obj1, obj3), "eq: same nodes")
    obj3 = [9, 10, 12, 13]
    CALL OK(.NOT. FaceData_eq(obj1, obj3), "eq: other fourth node")
    CALL OK(FaceData_lt(obj2, obj1), "lt: 1 < 9")
    CALL OK(.NOT. FaceData_lt(obj1, obj2), "lt: not 9 < 1")
  END BLOCK

  ! Test 3: SetID, Copy and Deallocate
  BLOCK
    CALL FaceData_SetID(obj1, 3_I4B)
    CALL OK(obj1%id .EQ. 3_I4B, "SetID")
    CALL FaceData_Copy(obj1=obj3, obj2=obj1)
    CALL OK(ALL(obj3%VALUE .EQ. [9, 10, 12, 11]) .AND. &
            obj3%id .EQ. 3_I4B, "Copy")
    CALL FaceData_Deallocate(obj3)
    CALL OK(ALL(obj3%VALUE .EQ. 0) .AND. obj3%id .EQ. 0_I4B, &
            "Deallocate")
  END BLOCK

  ! Test 4: Pointer allocates a new face
  BLOCK
    TYPE(FaceData_), POINTER :: ptr
    LOGICAL(LGT) :: isok
    ptr => FaceData_Pointer([2, 4, 8])
    isok = ASSOCIATED(ptr)
    CALL OK(isok, "Pointer: associated")
    IF (isok) THEN
      CALL OK(ALL(ptr%VALUE .EQ. [2, 4, 8, 0]), "Pointer: values")
      DEALLOCATE (ptr)
    END IF
  END BLOCK

END PROGRAM main
