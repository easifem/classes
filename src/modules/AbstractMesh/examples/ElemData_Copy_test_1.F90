!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy, compare and allocate Elemdata_
!
! Elemdata_Copy copies all data of an element; the assignment
! operator calls it. Elemdata_eq compares two elements by their global
! element number. Elemdata_SetID sets the local element number.
! Elemdata_Pointer allocates a new element with default data.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: ASSIGNMENT(=)
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Copy
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_eq
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalNodes
  USE Elemdata_Class, ONLY: Elemdata_globalElemNum
  USE Elemdata_Class, ONLY: Elemdata_isActive
  USE Elemdata_Class, ONLY: Elemdata_localElemNum
  USE Elemdata_Class, ONLY: Elemdata_name
  USE Elemdata_Class, ONLY: Elemdata_Pointer
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE Elemdata_Class, ONLY: Elemdata_SetID
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE GlobalData, ONLY: Quadrangle4
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: obj1, obj2, obj3

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=obj1, globalElemNum=13_I4B, localElemNum=1_I4B, &
                    globalNodes=[1, 5, 9, 7], name=Quadrangle4, &
                    isActive=.FALSE._LGT)

  ! Test 1: Copy
  BLOCK
    INTEGER(I4B) :: buf(4), tsize
    CALL Elemdata_Copy(obj1=obj2, obj2=obj1)
    CALL OK(Elemdata_globalElemNum(obj2) .EQ. 13_I4B, "Copy: number")
    CALL OK(Elemdata_name(obj2) .EQ. Quadrangle4, "Copy: name")
    CALL OK(.NOT. Elemdata_isActive(obj2), "Copy: isActive")
    CALL Elemdata_GetGlobalNodes(obj=obj2, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [1, 5, 9, 7]), "Copy: nodes")
  END BLOCK

  ! Test 2: assignment calls Copy
  BLOCK
    obj3 = obj1
    CALL OK(Elemdata_globalElemNum(obj3) .EQ. 13_I4B, &
            "ASSIGNMENT(=): number")
  END BLOCK

  ! Test 3: eq compares the global element numbers
  BLOCK
    CALL OK(Elemdata_eq(obj1, obj2), "eq: same number")
    CALL Elemdata_Set(obj=obj2, globalElemNum=15_I4B)
    CALL OK(.NOT. Elemdata_eq(obj1, obj2), "eq: other number")
  END BLOCK

  ! Test 4: SetID sets the local element number
  BLOCK
    CALL Elemdata_SetID(obj2, 4_I4B)
    CALL OK(Elemdata_localElemNum(obj2) .EQ. 4_I4B, "SetID")
  END BLOCK

  ! Test 5: Pointer allocates a new element
  BLOCK
    CLASS(Elemdata_), POINTER :: ptr
    LOGICAL(LGT) :: isok
    ptr => Elemdata_Pointer()
    isok = ASSOCIATED(ptr)
    CALL OK(isok, "Pointer: associated")
    IF (isok) THEN
      CALL OK(Elemdata_globalElemNum(ptr) .EQ. 0_I4B, &
              "Pointer: default number")
      CALL OK(Elemdata_isActive(ptr), "Pointer: default isActive")
      DEALLOCATE (ptr)
    END IF
  END BLOCK

  CALL Elemdata_Deallocate(obj1)
  CALL Elemdata_Deallocate(obj2)
  CALL Elemdata_Deallocate(obj3)
END PROGRAM main
