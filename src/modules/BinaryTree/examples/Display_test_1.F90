!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display an IntBinaryTree_ on the screen and in a file
!
! Display prints the message, the size and the values in increasing
! order.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: I4B
  USE IntBinaryTree_Class, ONLY: IntBinaryTree_
  USE IntTreeData_Class, ONLY: Initiate
  USE IntTreeData_Class, ONLY: IntTreeData_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(IntBinaryTree_) :: tree
  TYPE(IntTreeData_), TARGET :: vals(3)
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: keys(3) = [5, 3, 8]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO

  ! Test 1: Display a tree that is not initiated
  BLOCK
    CALL tree%Display("tree (not initiated):")
    CALL OK(.TRUE., "Display: tree not initiated")
  END BLOCK

  CALL tree%Initiate()
  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 2: Display a filled tree on the screen
  BLOCK
    CALL tree%Display("tree:")
    CALL OK(.TRUE., "Display: filled tree on screen")
  END BLOCK

  ! Test 3: Display writes the values in increasing order to a unit
  BLOCK
    INTEGER(I4B) :: unitno, ios, pos(3)
    CHARACTER(256) :: line, errmsg
    CHARACTER(1), PARAMETER :: digits(3) = ["3", "5", "8"]
    INTEGER(I4B) :: nline, jj

    OPEN (newunit=unitno, status="scratch", action="readwrite")
    CALL tree%Display("tree:", unitno=unitno)
    REWIND (unitno)

    ! Record the line on which each value appears last
    pos = 0
    nline = 0
    readloop: DO
      READ (unitno, "(A)", iostat=ios, iomsg=errmsg) line
      IF (ios .NE. 0) EXIT readloop
      nline = nline + 1
      IF (INDEX(line, "node%") .EQ. 0) CYCLE readloop
      DO jj = 1, 3
        IF (INDEX(line, digits(jj)) .GT. 0) pos(jj) = nline
      END DO
    END DO readloop
    CLOSE (unitno)

    CALL OK(ALL(pos .GT. 0), "Display: all values written")
    CALL OK(pos(1) .LT. pos(2) .AND. pos(2) .LT. pos(3), &
            "Display: values in increasing order")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
