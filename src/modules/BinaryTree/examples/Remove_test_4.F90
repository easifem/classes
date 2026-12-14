!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Remove(z) refuses a node that belongs to another tree
!
! z comes from GetNode of another tree. In a debug build Remove(z)
! raises an error and changes neither tree.
! The test turns off stop-on-error, so the program goes on.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE IntBinaryTree_Class, ONLY: IntBinaryTree_
  USE IntTreeData_Class, ONLY: Initiate
  USE IntTreeData_Class, ONLY: IntTreeData_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(IntBinaryTree_) :: tree, other, z
  TYPE(IntTreeData_), TARGET :: vals(5), others(2)
  TYPE(IntTreeData_), POINTER :: p
  INTEGER(I4B) :: ii, nerr
  LOGICAL(LGT) :: isok
  INTEGER(I4B), PARAMETER :: keys(5) = [5, 3, 8, 1, 4]
  INTEGER(I4B), PARAMETER :: otherKeys(2) = [10, 20]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO
  DO ii = 1, SIZE(otherKeys)
    CALL Initiate(others(ii), otherKeys(ii))
  END DO

  CALL tree%Initiate()
  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  CALL other%Initiate()
  DO ii = 1, SIZE(others)
    CALL other%Insert(others(ii))
  END DO

  ! Test 1: Remove(z) with z from another tree changes nothing
  BLOCK
    z = other%GetNode(IntTreeData_(20))

    CALL e%SetStopOnError(.FALSE.)
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL tree%Remove(z)
    CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
            "Remove(z): error for a node of another tree")
    CALL e%SetStopOnError(.TRUE.)

    CALL OK(tree%Size() .EQ. 5, "Remove(z): Size of tree kept")

    isok = .TRUE.
    DO ii = 1, SIZE(keys)
      p => tree%GetValuePointer(IntTreeData_(keys(ii)))
      isok = isok .AND. ASSOCIATED(p, vals(ii))
    END DO
    CALL OK(isok, "Remove(z): values of tree kept")

    CALL OK(other%Size() .EQ. 2, "Remove(z): Size of other kept")
    p => other%GetValuePointer(IntTreeData_(20))
    CALL OK(ASSOCIATED(p, others(2)), "Remove(z): value of other kept")

    CALL z%Unlink()
  END BLOCK

  CALL other%DEALLOCATE()
  CALL tree%DEALLOCATE()

END PROGRAM main
