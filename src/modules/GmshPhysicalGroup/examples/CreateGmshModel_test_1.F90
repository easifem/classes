!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add Gmsh physical groups to a Gmsh model
!
! CreateGmshModel adds the physical group to the current Gmsh model.
! Synchronize the geo kernel before, so the entities exist in the
! model. A group with indx > 0 keeps its tag. A group with indx = 0
! gets the tag that Gmsh chooses, and CreateGmshModel stores it in
! indx. A group without tags is not added.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(Gmsh_) :: gmsh
TYPE(GmshPhysicalGroup_) :: g1, g2, g3
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GmshPhysicalGroup_test")

! three geometric points with tags 1, 2, 3
ierr = gmsh%model%geo%AddPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=h, tag=1)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=h, tag=2)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=h, tag=3)
ierr = gmsh%model%geo%Synchronize()

CALL g1%Initiate(dim=0, tags=[1, 2], name="corners", indx=5)
CALL g2%Initiate(dim=0, tags=[3], name="top", indx=0)
CALL g3%SetName(name="noTags")

CALL g1%CreateGmshModel(gmsh=gmsh)
CALL g2%CreateGmshModel(gmsh=gmsh)
CALL g3%CreateGmshModel(gmsh=gmsh)

! Test 1: a group with a tag keeps it
BLOCK
  CALL OK(g1%GetIndx() .EQ. 5, "g1: tag kept")
END BLOCK

! Test 2: a group without a tag gets a tag from Gmsh
BLOCK
  CALL OK(g2%GetIndx() .GT. 0, "g2: tag from Gmsh")
  CALL OK(g2%GetIndx() .NE. 5, "g2: tag differs from g1")
END BLOCK

! Test 3: the model has two physical groups; g3 is not added
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetPhysicalGroups(dimTags=dimTags, dim=-1)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "two physical groups")
  CALL OK(g3%GetIndx() .EQ. 0, "g3: indx unchanged")
END BLOCK

! Test 4: Gmsh has the name and the entities of g1
BLOCK
  CHARACTER(64) :: name
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  ierr = gmsh%model%GetPhysicalName(dim=0, tag=5, name=name)
  CALL OK(TRIM(name) .EQ. "corners", "g1: name in model")
  ierr = gmsh%model%GetEntitiesForPhysicalGroup(dim=0, tag=5, &
                                                tags=tags)
  CALL OK(SIZE(tags) .EQ. 2, "g1: two entities")
  CALL OK(ALL(tags .EQ. [1, 2]), "g1: entities 1 and 2")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
