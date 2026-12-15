!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Create groups from paths without a leading slash
!
! Mkalldir takes a path without a leading slash from the root group. It
! creates all missing groups of the path, including the first one.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "Mkalldir_test_2.h5"
  TYPE(HDF5File_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()

  ! Test 1: the first group is missing
  BLOCK
    CALL obj%Mkalldir("a/b/c")
    CALL OK(obj%IsGroup("/a"), "Mkalldir: /a")
    CALL OK(obj%IsGroup("/a/b"), "Mkalldir: /a/b")
    CALL OK(obj%IsGroup("/a/b/c"), "Mkalldir: /a/b/c")
  END BLOCK

  ! Test 2: the first group exists
  BLOCK
    CALL obj%Mkalldir("a/d")
    CALL OK(obj%Ngrp("/a") .EQ. 2, "Mkalldir: two groups in /a")
  END BLOCK

  ! Test 3: a single group, no slash in the path
  BLOCK
    CALL obj%Mkalldir("f")
    CALL OK(obj%IsGroup("/f"), "Mkalldir: /f")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
