!> author: Shion Shimizu
! date: 2026-12-22
! summary: Add physical groups to the current Gmsh model
!
! AddPhysicalGroup adds a physical group of dimension dim with the
! entities tags. A given tag and name are passed to Gmsh. Without a tag,
! Gmsh chooses one and AddPhysicalGroup returns it. Without a name, the
! group has no name.
!
! The tests check:
!
! - a group with tag 5 and name "corners": tag, name and entities,
! - a group without tag: Gmsh chooses a new tag, the name is kept,
! - a group without name: the tag is kept, the name is empty.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Gmsh_Class, ONLY: Gmsh_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(Gmsh_) :: gmsh
INTEGER(I4B) :: ierr, tag1, tag2, tag3
INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
CHARACTER(64) :: name

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("AddPhysicalGroup_test")

! three geometric points with tags 1, 2, 3
ierr = gmsh%model%geo%AddPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=h, tag=1)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=h, tag=2)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=h, tag=3)
ierr = gmsh%model%geo%Synchronize()

tag1 = gmsh%model%AddPhysicalGroup(dim=0, tags=[1, 2], tag=5, &
                                   name="corners")
tag2 = gmsh%model%AddPhysicalGroup(dim=0, tags=[3], name="top")
tag3 = gmsh%model%AddPhysicalGroup(dim=0, tags=[1], tag=7)

ierr = gmsh%model%GetPhysicalGroups(dimTags=dimTags, dim=0)

! Test 1: tag and name are passed to Gmsh
BLOCK
  INTEGER(I4B), ALLOCATABLE :: tags(:)

  CALL OK(tag1 .EQ. 5, "tag 5: returned")
  CALL OK(HasGroup(5), "tag 5: group in model")
  ierr = gmsh%model%GetPhysicalName(dim=0, tag=5, name=name)
  CALL OK(TRIM(name) .EQ. "corners", "tag 5: name in model")

  ! asking Gmsh for the entities of a missing group is not safe
  IF (HasGroup(5)) THEN
    ierr = gmsh%model%GetEntitiesForPhysicalGroup(dim=0, tag=5, &
                                                  tags=tags)
    CALL OK(SIZE(tags) .EQ. 2, "tag 5: two entities")
    CALL OK(ALL(tags .EQ. [1, 2]), "tag 5: entities 1 and 2")
  ELSE
    CALL OK(.FALSE., "tag 5: two entities")
    CALL OK(.FALSE., "tag 5: entities 1 and 2")
  END IF
END BLOCK

! Test 2: without tag, Gmsh chooses a new tag
BLOCK
  CALL OK(tag2 .GT. 0, "no tag: positive tag")
  CALL OK(tag2 .NE. 5 .AND. tag2 .NE. 7, "no tag: new tag")
  CALL OK(HasGroup(tag2), "no tag: group in model")
  ierr = gmsh%model%GetPhysicalName(dim=0, tag=tag2, name=name)
  CALL OK(TRIM(name) .EQ. "top", "no tag: name in model")
END BLOCK

! Test 3: without name, the group has no name
BLOCK
  CALL OK(tag3 .EQ. 7, "no name: tag 7 returned")
  CALL OK(HasGroup(7), "no name: group in model")
  ierr = gmsh%model%GetPhysicalName(dim=0, tag=7, name=name)
  CALL OK(LEN_TRIM(name) .EQ. 0, "no name: empty name")
END BLOCK

CALL OK(SIZE(dimTags, 2) .EQ. 3, "three physical groups")

ierr = gmsh%Finalize()

CONTAINS

! True if the model has the physical group (0, tag)
FUNCTION HasGroup(tag) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: tag
  LOGICAL(LGT) :: ans

  ans = ANY(dimTags(1, :) .EQ. 0 .AND. dimTags(2, :) .EQ. tag)
END FUNCTION HasGroup

END PROGRAM main
