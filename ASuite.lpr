program ASuite;

{$MODE Delphi}

{$I ASuite.inc}

uses
  {$IFDEF UseCThreads}
  cthreads,
  {$ENDIF}
  Forms,
  SysUtils,
  LCLIntf, Interfaces,
  mormot.db.raw.sqlite3.static,
  Kernel.Instance in 'Library\Kernel.Instance.pas',
  Kernel.Manager in 'Library\Kernel.Manager.pas',
  AppConfig.Main in 'Library\AppConfig.Main.pas',
  Forms.GraphicMenu in 'Forms\Forms.GraphicMenu.pas' {frmGraphicMenu},
  Forms.Main in 'Forms\Forms.Main.pas' {frmMain},
  DataModules.Icons in 'DataModules\DataModules.Icons.pas' {dmImages: TDataModule},
  DataModules.TrayMenu in 'DataModules\DataModules.TrayMenu.pas' {dmTrayMenu: TDataModule},
  Kernel.Consts in 'Library\Kernel.Consts.pas',
  UniqueInstanceRaw,
  HlpHashFactory;

{$R *.res} 

var
  hash, identifier: string;

begin
  {$IFDEF DEBUG}
  globalSkipIfNoLeaks := True;
  {$ENDIF}

  hash := THashFactory.THash32.CreateXXHash32().ComputeString(Application.ExeName, TEncoding.UTF8).ToString();
  identifier := 'ASuite.SingleInstance.' + hash;

  if not(InstanceRunning(identifier, True)) then
  begin
    // Set up -gh output for the Leakview package. AppImages and installed
    // packages may run with a read-only working directory, so write a
    // per-process trace in the temporary directory instead of the current one.
    {$IFDEF DEBUG}
    SetHeapTraceOutput(IncludeTrailingPathDelimiter(GetTempDir) +
      'ASuite-' + IntToHex(GetProcessID, 8) + '-heap.trc');
    {$ENDIF}

    Application.Scaled := True;
    Application.Initialize;
    Application.Title := APP_TITLE;

    //The data modules must be created BEFORE the forms that use their
    //ImageLists (frmMain, frmGraphicMenu): Application frees owned
    //components in reverse creation order, so this keeps dmImages alive
    //until every control that references dmImages.ilIcons is gone.
    Application.CreateForm(TdmImages, dmImages);
    Application.CreateForm(TdmTrayMenu, dmTrayMenu);
    Application.CreateForm(TfrmMain, frmMain);
    Application.CreateForm(TfrmGraphicMenu, frmGraphicMenu);

  //Show MainForm and/or TrayMenu
    Application.ShowMainForm := Config.ShowPanelAtStartUp;
    if (Config.ShowGraphicMenuAtStartUp) then
      dmTrayMenu.ShowGraphicMenu;
    Application.Run;
  end;
end.
