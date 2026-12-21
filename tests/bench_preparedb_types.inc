{ Generated: 80 models chained by FK to the primary key of the previous one.
  Each model also has a text and a numeric column. Do not edit by hand. }
type
  TBench01 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench02 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench03 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench04 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench05 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench06 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench07 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench08 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench09 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench10 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench11 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench12 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench13 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench14 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench15 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench16 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench17 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench18 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench19 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench20 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench21 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench22 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench23 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench24 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench25 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench26 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench27 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench28 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench29 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench30 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench31 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench32 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench33 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench34 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench35 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench36 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench37 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench38 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench39 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench40 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench41 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench42 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench43 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench44 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench45 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench46 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench47 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench48 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench49 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench50 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench51 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench52 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench53 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench54 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench55 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench56 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench57 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench58 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench59 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench60 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench61 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench62 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench63 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench64 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench65 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench66 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench67 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench68 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench69 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench70 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench71 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench72 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench73 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench74 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench75 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench76 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench77 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench78 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench79 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

  TBench80 = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FPrevId: TDFIntNull;
    FName: TDFStringNull;
    FQty: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property PrevId: TDFIntNull read FPrevId write FPrevId;
    property Name: TDFStringNull read FName write FName;
    property Qty: TDFIntNull read FQty write FQty;
  end;

