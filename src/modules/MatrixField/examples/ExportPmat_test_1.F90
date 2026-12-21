!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Export the preconditioner to HDF5 and import it back
!
! The matrix field is initiated from the scalar field u (6 x 6). Its
! preconditioner `pmat` is filled by hand, so every entry is known.
! SetPrecondition_test_2.F90 does the same with factors of
! SetPrecondition.
!
!- Export calls ExportPmat, which writes `pmat` to "/K/pmat".
!- Import finds "/K/pmat" and calls ImportPmat, so the imported field
!  has the same preconditioner.
!- ImportPmat can also be called directly with the group "/K/pmat".
!- ExportPmat writes nothing when `isPmatInitiated` is false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
CHARACTER(*), PARAMETER :: filename = "./ExportPmat_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj, obj2, obj3
TYPE(HDF5File_) :: h5

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)
CALL obj%Set(VALUE=1.0_DFP)

obj%isPmatInitiated = math%yes
obj%pmat%isInitiated = math%yes
obj%pmat%pmatName = 3
obj%pmat%nnz = 8
obj%pmat%nrow = 6
obj%pmat%ncol = 6
obj%pmat%lfil = 2
obj%pmat%mbloc = 4
obj%pmat%alpha = 0.5_DFP
obj%pmat%droptol = 1.0E-4_DFP
obj%pmat%permtol = 0.1_DFP
obj%pmat%A = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, &
              0.0_DFP, 7.0_DFP]
obj%pmat%JA = [8, 9, 9, 9, 9, 9, 9, 2]
obj%pmat%JU = [8, 9, 9, 9, 9, 9]

CALL h5%Initiate(filename=filename, mode="NEW")
CALL h5%OPEN()
CALL obj%Export(hdf5=h5, group="/K")
CALL h5%DEALLOCATE()

! Test 1: Import reads the preconditioner from /K/pmat
BLOCK
  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL obj2%Import(hdf5=h5, group="/K", rowFedof=fedof, &
                   rowGeoFedof=geofedof)
  CALL h5%DEALLOCATE()

  CALL OK(obj2%isPmatInitiated, "Import: isPmatInitiated")
  CALL OK(obj2%pmat%isInitiated, "Import: pmat%isInitiated")
  CALL OK(obj2%pmat%pmatName .EQ. 3, "Import: pmatName")
  CALL OK(obj2%pmat%nnz .EQ. 8, "Import: nnz")
  CALL OK(obj2%pmat%nrow .EQ. 6 .AND. obj2%pmat%ncol .EQ. 6, &
          "Import: nrow, ncol")
  CALL OK(obj2%pmat%lfil .EQ. 2 .AND. obj2%pmat%mbloc .EQ. 4, &
          "Import: lfil, mbloc")
  CALL OK(ABS(obj2%pmat%alpha - 0.5_DFP) .LT. tol .AND. &
          ABS(obj2%pmat%droptol - 1.0E-4_DFP) .LT. tol .AND. &
          ABS(obj2%pmat%permtol - 0.1_DFP) .LT. tol, &
          "Import: alpha, droptol, permtol")
  CALL OK(ALL(ABS(obj2%pmat%A - obj%pmat%A) .LT. tol), "Import: A")
  CALL OK(ALL(obj2%pmat%JA .EQ. obj%pmat%JA), "Import: JA")
  CALL OK(ALL(obj2%pmat%JU .EQ. obj%pmat%JU), "Import: JU")
  CALL OK(.NOT. ALLOCATED(obj2%pmat%IA), "Import: IA not written")
END BLOCK

! Test 2: ImportPmat called directly with the group of pmat
BLOCK
  CALL obj3%Initiate(obj2=u)
  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL obj3%ImportPmat(hdf5=h5, group="/K/pmat")
  CALL h5%DEALLOCATE()

  CALL OK(obj3%isPmatInitiated, "ImportPmat: isPmatInitiated")
  CALL OK(obj3%pmat%nnz .EQ. 8, "ImportPmat: nnz")
  CALL OK(ALL(ABS(obj3%pmat%A - obj%pmat%A) .LT. tol), "ImportPmat: A")
END BLOCK

! Test 3: without a preconditioner nothing is written to /K/pmat
BLOCK
  LOGICAL(LGT) :: isok

  obj%isPmatInitiated = math%no
  CALL h5%Initiate(filename=filename, mode="NEW")
  CALL h5%OPEN()
  CALL obj%Export(hdf5=h5, group="/K")
  CALL h5%DEALLOCATE()

  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  isok = .NOT. h5%PathExists("/K/pmat")
  CALL h5%DEALLOCATE()
  CALL OK(isok, "ExportPmat: no /K/pmat without preconditioner")
END BLOCK

CALL obj3%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
