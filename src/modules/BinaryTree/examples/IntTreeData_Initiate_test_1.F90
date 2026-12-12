!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Create, display and reset IntTreeData_ values
!
! Initiate sets the integer of an IntTreeData_. IntTreeData_Pointer
! allocates a new IntTreeData_ and returns a pointer to it.
! IntTreeData_Deallocate resets the integer to zero.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE IntTreeData_Class, ONLY: Initiate
  USE IntTreeData_Class, ONLY: IntTreeData_
  USE IntTreeData_Class, ONLY: IntTreeData_Deallocate
  USE IntTreeData_Class, ONLY: IntTreeData_Display
  USE IntTreeData_Class, ONLY: IntTreeData_Pointer
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  ! Test 1: a declared value is zero
  BLOCK
    TYPE(IntTreeData_) :: obj

    CALL OK(obj%VALUE .EQ. 0, "IntTreeData_: default value is 0")
  END BLOCK

  ! Test 2: Initiate sets the value
  BLOCK
    TYPE(IntTreeData_) :: obj

    CALL Initiate(obj, -7)
    CALL OK(obj%VALUE .EQ. -7, "Initiate: sets the value")
  END BLOCK

  ! Test 3: IntTreeData_Pointer allocates a new value
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => IntTreeData_Pointer(42)
    CALL OK(ASSOCIATED(p), "IntTreeData_Pointer: associated")
    CALL OK(p%VALUE .EQ. 42, "IntTreeData_Pointer: value")
    DEALLOCATE (p)
  END BLOCK

  ! Test 4: IntTreeData_Deallocate resets the value
  BLOCK
    TYPE(IntTreeData_) :: obj

    CALL Initiate(obj, 9)
    CALL IntTreeData_Deallocate(obj)
    CALL OK(obj%VALUE .EQ. 0, "IntTreeData_Deallocate: value is 0")
  END BLOCK

  ! Test 5: IntTreeData_Display writes the message and the value
  BLOCK
    TYPE(IntTreeData_) :: obj

    CALL Initiate(obj, 11)
    CALL IntTreeData_Display(obj, "obj: ")
    CALL OK(.TRUE., "IntTreeData_Display: runs")
  END BLOCK

END PROGRAM main
