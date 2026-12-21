!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Initiate a normal and a tangential boundary condition
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The boundary is line 1 of square_3x2.h5 (the bottom edge).
!
! A normal or tangential condition acts on no single component, so its
! degree of freedom number is 0. The tests check that:
!
! - Initiate with isNormal and without idof gives idof = 0,
! - Initiate with isTangent and without idof gives idof = 0,
! - Initiate with isNormal and idof = 0 gives the same,
! - Initiate with isNormal = .FALSE. keeps the default idof.

PROGRAM main
USE AbstractBC_Class, ONLY: TypeBCOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(DirichletBC_) :: obj
LOGICAL(LGT) :: isNormal, isTangent

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

! Test 1: normal condition, no idof
CALL obj%Initiate(boundary=boundary, dom=dom, isNormal=math%yes)
CALL obj%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(isNormal .AND. .NOT. isTangent, "normal: isNormal")
CALL OK(obj%GetDOFNo() .EQ. 0, "normal: idof is 0")

! Test 2: tangential condition, no idof
CALL obj%Initiate(boundary=boundary, dom=dom, isTangent=math%yes)
CALL obj%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(isTangent .AND. .NOT. isNormal, "tangent: isTangent")
CALL OK(obj%GetDOFNo() .EQ. 0, "tangent: idof is 0")

! Test 3: normal condition, idof = 0
CALL obj%Initiate(boundary=boundary, dom=dom, isNormal=math%yes, &
                  idof=0_I4B)
CALL OK(obj%GetDOFNo() .EQ. 0, "normal, idof=0: idof is 0")

! Test 4: neither normal nor tangential
CALL obj%Initiate(boundary=boundary, dom=dom, isNormal=math%no, &
                  isTangent=math%no)
CALL OK(obj%GetDOFNo() .EQ. TypeBCOpt%idof, "ordinary: default idof")

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
