!> author: Shion Shimizu
! date: 2026-12-22
! summary: Generate recombines the surfaces when recombineAll is true
!
! The table [dam] of GmshEarthenDamMesh2.toml has recombineAll = true.
! Generate sets the Gmsh option Mesh.RecombineAll to 1, so the mesh of
! the surface has quadrangles. The table [empty] has recombineAll =
! false (the default); Generate sets the option to 0, so a new mesh of
! the same model has only triangles.
!
! The counts come from the Gmsh options Mesh.NbQuadrangles and
! Mesh.NbTriangles.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshEarthenDamMesh2_Class, ONLY: GmshEarthenDamMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshEarthenDamMesh2.toml"
TYPE(Gmsh_) :: gmsh
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0_I4B)
ierr = gmsh%model%Add("dam")

! Test 1: recombineAll = true gives quadrangles
BLOCK
  TYPE(GmshEarthenDamMesh2_) :: obj
  REAL(DFP) :: val

  CALL obj%ImportFromToml(tomlName="dam", filename=filename)
  CALL obj%Generate(gmsh=gmsh)

  ierr = gmsh%option%GetNumber(name="Mesh.RecombineAll", VALUE=val)
  CALL OK(NINT(val) .EQ. 1, "true: Mesh.RecombineAll is 1")
  ierr = gmsh%option%GetNumber(name="Mesh.NbQuadrangles", VALUE=val)
  CALL OK(NINT(val) .GT. 0, "true: the mesh has quadrangles")
END BLOCK

! Test 2: recombineAll = false gives only triangles
BLOCK
  TYPE(GmshEarthenDamMesh2_) :: obj
  REAL(DFP) :: val

  CALL obj%ImportFromToml(tomlName="empty", filename=filename)
  CALL obj%Generate(gmsh=gmsh)

  ierr = gmsh%option%GetNumber(name="Mesh.RecombineAll", VALUE=val)
  CALL OK(NINT(val) .EQ. 0, "false: Mesh.RecombineAll is 0")
  ierr = gmsh%option%GetNumber(name="Mesh.NbQuadrangles", VALUE=val)
  CALL OK(NINT(val) .EQ. 0, "false: no quadrangles")
  ierr = gmsh%option%GetNumber(name="Mesh.NbTriangles", VALUE=val)
  CALL OK(NINT(val) .GT. 0, "false: the mesh has triangles")
END BLOCK

ierr = gmsh%Finalize()

END PROGRAM main
