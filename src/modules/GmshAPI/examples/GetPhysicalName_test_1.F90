!> author: Shion Shimizu
! date: 2026-12-22
! summary: Read the name of a physical group several times
!
! GetPhysicalName copies the name that Gmsh returns and frees it. The
! test reads the name several times. It also checks GetCurrent and
! GetFileName of GmshModel_, which read a string from Gmsh the same way.
!
! Gmsh keeps physical names by (dim, tag), so the name is set with
! SetPhysicalName without adding a physical group.
!
! The tests check:
!
! - SetPhysicalName then GetPhysicalName, three times in a row,
! - a missing name gives an empty string,
! - GetCurrent gives the name of the current model,
! - SetFileName then GetFileName gives the file name back.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
INTEGER(I4B), PARAMETER :: tag = 3
INTEGER(I4B) :: ierr, ii
CHARACTER(64) :: name

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GetPhysicalName_test")

ierr = gmsh%model%SetPhysicalName(dim=0, tag=tag, name="corner")

! Test 1: the name, read three times
BLOCK
  DO ii = 1, 3
    ierr = gmsh%model%GetPhysicalName(dim=0, tag=tag, name=name)
    CALL OK(TRIM(name) .EQ. "corner", "GetPhysicalName: corner")
  END DO
END BLOCK

! Test 2: a missing group has no name
BLOCK
  ierr = gmsh%model%GetPhysicalName(dim=0, tag=tag + 10, name=name)
  CALL OK(LEN_TRIM(name) .EQ. 0, "GetPhysicalName: missing is empty")
END BLOCK

! Test 3: name of the current model
BLOCK
  ierr = gmsh%model%GetCurrent(name=name)
  CALL OK(TRIM(name) .EQ. "GetPhysicalName_test", "GetCurrent")
END BLOCK

! Test 4: file name of the current model
BLOCK
  ierr = gmsh%model%SetFileName(fileName="abc.geo")
  ierr = gmsh%model%GetFileName(fileName=name)
  CALL OK(TRIM(name) .EQ. "abc.geo", "GetFileName")
END BLOCK

ierr = gmsh%Finalize()

END PROGRAM main
