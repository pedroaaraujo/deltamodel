procedure TBench01.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n01';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench02.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n02';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench01, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench03.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n03';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench02, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench04.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n04';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench03, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench05.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n05';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench04, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench06.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n06';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench05, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench07.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n07';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench06, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench08.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n08';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench07, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench09.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n09';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench08, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench10.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n10';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench09, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench11.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n11';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench10, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench12.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n12';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench11, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench13.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n13';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench12, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench14.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n14';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench13, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench15.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n15';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench14, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench16.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n16';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench15, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench17.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n17';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench16, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench18.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n18';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench17, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench19.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n19';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench18, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench20.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n20';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench19, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench21.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n21';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench20, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench22.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n22';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench21, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench23.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n23';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench22, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench24.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n24';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench23, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench25.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n25';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench24, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench26.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n26';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench25, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench27.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n27';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench26, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench28.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n28';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench27, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench29.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n29';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench28, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench30.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n30';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench29, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench31.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n31';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench30, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench32.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n32';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench31, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench33.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n33';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench32, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench34.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n34';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench33, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench35.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n35';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench34, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench36.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n36';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench35, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench37.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n37';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench36, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench38.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n38';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench37, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench39.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n39';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench38, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench40.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n40';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench39, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench41.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n41';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench40, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench42.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n42';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench41, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench43.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n43';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench42, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench44.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n44';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench43, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench45.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n45';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench44, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench46.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n46';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench45, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench47.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n47';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench46, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench48.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n48';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench47, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench49.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n49';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench48, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench50.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n50';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench49, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench51.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n51';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench50, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench52.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n52';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench51, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench53.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n53';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench52, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench54.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n54';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench53, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench55.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n55';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench54, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench56.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n56';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench55, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench57.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n57';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench56, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench58.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n58';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench57, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench59.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n59';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench58, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench60.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n60';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench59, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench61.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n61';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench60, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench62.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n62';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench61, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench63.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n63';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench62, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench64.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n64';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench63, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench65.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n65';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench64, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench66.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n66';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench65, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench67.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n67';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench66, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench68.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n68';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench67, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench69.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n69';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench68, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench70.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n70';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench69, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench71.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n71';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench70, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench72.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n72';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench71, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench73.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n73';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench72, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench74.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n74';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench73, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench75.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n75';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench74, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench76.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n76';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench75, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench77.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n77';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench76, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench78.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n78';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench77, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench79.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n79';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench78, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure TBench80.AfterConstruction;
begin
  inherited;
  TableName := 'bench_n80';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  PrevId.FieldName := 'prev_id';
  PrevId.ForeignKey.References(TBench79, 'id', fkNone, fkNone);
  Name.FieldName := 'name';
  Qty.FieldName := 'qty';
end;

procedure RegisterBenchModels(ASchema: TDeltaORMSchema);
begin
  // Referencing tables first: the worst case for table ordering.

  ASchema.RegisterModel(TBench80);
  ASchema.RegisterModel(TBench79);
  ASchema.RegisterModel(TBench78);
  ASchema.RegisterModel(TBench77);
  ASchema.RegisterModel(TBench76);
  ASchema.RegisterModel(TBench75);
  ASchema.RegisterModel(TBench74);
  ASchema.RegisterModel(TBench73);
  ASchema.RegisterModel(TBench72);
  ASchema.RegisterModel(TBench71);
  ASchema.RegisterModel(TBench70);
  ASchema.RegisterModel(TBench69);
  ASchema.RegisterModel(TBench68);
  ASchema.RegisterModel(TBench67);
  ASchema.RegisterModel(TBench66);
  ASchema.RegisterModel(TBench65);
  ASchema.RegisterModel(TBench64);
  ASchema.RegisterModel(TBench63);
  ASchema.RegisterModel(TBench62);
  ASchema.RegisterModel(TBench61);
  ASchema.RegisterModel(TBench60);
  ASchema.RegisterModel(TBench59);
  ASchema.RegisterModel(TBench58);
  ASchema.RegisterModel(TBench57);
  ASchema.RegisterModel(TBench56);
  ASchema.RegisterModel(TBench55);
  ASchema.RegisterModel(TBench54);
  ASchema.RegisterModel(TBench53);
  ASchema.RegisterModel(TBench52);
  ASchema.RegisterModel(TBench51);
  ASchema.RegisterModel(TBench50);
  ASchema.RegisterModel(TBench49);
  ASchema.RegisterModel(TBench48);
  ASchema.RegisterModel(TBench47);
  ASchema.RegisterModel(TBench46);
  ASchema.RegisterModel(TBench45);
  ASchema.RegisterModel(TBench44);
  ASchema.RegisterModel(TBench43);
  ASchema.RegisterModel(TBench42);
  ASchema.RegisterModel(TBench41);
  ASchema.RegisterModel(TBench40);
  ASchema.RegisterModel(TBench39);
  ASchema.RegisterModel(TBench38);
  ASchema.RegisterModel(TBench37);
  ASchema.RegisterModel(TBench36);
  ASchema.RegisterModel(TBench35);
  ASchema.RegisterModel(TBench34);
  ASchema.RegisterModel(TBench33);
  ASchema.RegisterModel(TBench32);
  ASchema.RegisterModel(TBench31);
  ASchema.RegisterModel(TBench30);
  ASchema.RegisterModel(TBench29);
  ASchema.RegisterModel(TBench28);
  ASchema.RegisterModel(TBench27);
  ASchema.RegisterModel(TBench26);
  ASchema.RegisterModel(TBench25);
  ASchema.RegisterModel(TBench24);
  ASchema.RegisterModel(TBench23);
  ASchema.RegisterModel(TBench22);
  ASchema.RegisterModel(TBench21);
  ASchema.RegisterModel(TBench20);
  ASchema.RegisterModel(TBench19);
  ASchema.RegisterModel(TBench18);
  ASchema.RegisterModel(TBench17);
  ASchema.RegisterModel(TBench16);
  ASchema.RegisterModel(TBench15);
  ASchema.RegisterModel(TBench14);
  ASchema.RegisterModel(TBench13);
  ASchema.RegisterModel(TBench12);
  ASchema.RegisterModel(TBench11);
  ASchema.RegisterModel(TBench10);
  ASchema.RegisterModel(TBench09);
  ASchema.RegisterModel(TBench08);
  ASchema.RegisterModel(TBench07);
  ASchema.RegisterModel(TBench06);
  ASchema.RegisterModel(TBench05);
  ASchema.RegisterModel(TBench04);
  ASchema.RegisterModel(TBench03);
  ASchema.RegisterModel(TBench02);
  ASchema.RegisterModel(TBench01);
end;
