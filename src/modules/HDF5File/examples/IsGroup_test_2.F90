!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Check if a soft link is a group
!
! IsGroup follows soft links. A link without a target (dangling link) is
! not a group, and IsGroup raises no error for it.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5, ONLY: H5LCREATE_SOFT_F
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "IsGroup_test_2.h5"
  TYPE(HDF5File_) :: obj
  INTEGER :: ierr

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()

  CALL obj%Mkdir("/grp")
  CALL obj%WRITE(dsetname="/grp/data", vals=1.0_DFP)
  CALL H5LCREATE_SOFT_F("/grp", obj%file_id, "/toGroup", ierr)
  CALL H5LCREATE_SOFT_F("/grp/data", obj%file_id, "/toData", ierr)
  CALL H5LCREATE_SOFT_F("/missing", obj%file_id, "/dangling", ierr)

  ! Test 1: the target of the link decides
  BLOCK
    CALL OK(obj%IsGroup("/toGroup"), "IsGroup: link to a group")
    CALL OK(.NOT. obj%IsGroup("/toData"), "IsGroup: link to a dataset")
  END BLOCK

  ! Test 2: a dangling link is not a group and raises no error
  BLOCK
    INTEGER(I4B) :: nerr
    LOGICAL :: isok
    CALL e%SetStopOnError(math%no)
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL OK(obj%PathExists("/dangling"), "PathExists: dangling link")
    isok = obj%IsGroup("/dangling")
    CALL OK(.NOT. isok, "IsGroup: dangling link")
    CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
            "IsGroup: no error for a dangling link")
    CALL e%SetStopOnError(math%yes)
  END BLOCK

  ! Test 3: the root group
  BLOCK
    CALL OK(obj%IsGroup("/"), "IsGroup: root group")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
