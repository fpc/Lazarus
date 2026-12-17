{
 *****************************************************************************
 *                               gtk3WSTrayIcon.pas                          *
 *                               ------------------                          *
 *                                                                           *
 *                                                                           *
 *****************************************************************************

 *****************************************************************************
  This file is part of the Lazarus Component Library (LCL)

  See the file COPYING.modifiedLGPL.txt, included in this distribution,
  for details about the license.
 *****************************************************************************

A unit that uses LibAppIndicator3-1 or libAyatana-AppIndicator3-1 to display a 
TrayIcon in GTK3.   Based on a GTK2 version by Anthony Walter, now works with 
many common Linux systems "out of the box" or with the addition of one of the
above mentioned libraries and possibly gnome-shell-extension-appindicator.

See Wiki for details and Limitations (Menu only, one Icon only....)
Also refer to discussion in ../gtk2/UnityWSCtrls.pas

When libxapp is installed and a panel shows XApp status icons (Cinnamon, MATE
and Xfce on Linux Mint), an XAppStatusIcon is used instead. It reports mouse
clicks, so OnClick, OnDblClick, OnMouseDown and OnMouseUp work there.
}


unit Gtk3WSTrayIcon;

interface

{$mode delphi}
uses
  GLib2, LazGtk3, LazGdkPixbuf2, gtk3widgets,
  Classes, SysUtils, ayatana_appindicator,
  Graphics, Controls, Forms, ExtCtrls, WSExtCtrls, LCLType, LazUTF8,
  FileUtil;

type
  TGtk3WSTrayIcon = class(TWSCustomTrayIcon)
  published
    class function Hide(const ATrayIcon: TCustomTrayIcon): Boolean; override;
    class function Show(const ATrayIcon: TCustomTrayIcon): Boolean; override;
    class procedure InternalUpdate(const ATrayIcon: TCustomTrayIcon); override;
    class function GetPosition(const ATrayIcon: TCustomTrayIcon): TPoint; override;
    class function ShowBalloonHint(const ATrayIcon: TCustomTrayIcon): Boolean; override;
  end;

function Gtk3XAppStatusIconInit: Boolean;

implementation

{X$define DEBUGAPPIND}

uses gtk3objects,     // TGtk3Image
  Menus;


var
  IconThemePath : string;                    // We must write our icon to a file.

type
  { TGtk3TrayIconHandle }

  TGtk3TrayIconHandle = class
  protected
    FTrayIcon: TCustomTrayIcon;
  public
    procedure Update; virtual; abstract;
  end;

  { TAppIndTrayIconHandle }

  TAppIndTrayIconHandle = class(TGtk3TrayIconHandle)
  private
    FName: string;
    FIconName: string;
  public
    constructor Create(TrayIcon: TCustomTrayIcon);
    destructor Destroy; override;
    procedure Update; override;
  end;

  { TXAppTrayIconHandle }

  TXAppTrayIconHandle = class(TGtk3TrayIconHandle)
  private
    FStatusIcon: Pointer;
    FIconPath: string;
    FIconCount: Integer;
    FMenu: Pointer;
    FPosition: TPoint;
    FLastPressTime: guint;
    procedure UpdateMenu;
  public
    constructor Create(TrayIcon: TCustomTrayIcon);
    destructor Destroy; override;
    procedure Update; override;
  end;

  TPopupMenuAccess = class(TPopupMenu);


var
  GlobalAppIndicator: PAppIndicator;
  GlobalIcon: Pointer;
  GlobalIconPath: string;
  GlobalAppIndicatorMenuOwner: TCustomTrayIcon;
  GlobalDetachedMenu: PGtkWidget;

constructor TAppIndTrayIconHandle.Create(TrayIcon: TCustomTrayIcon);
var
  NewIcon: Pointer;
begin
  inherited Create;
  FTrayIcon := TrayIcon;
  FName := 'app-' + IntToHex(IntPtr(Application), SizeOf(IntPtr) * 2) +
    '-' + IntToHex(GetProcessID, SizeOf(SizeUInt) * 2);
  NewIcon := nil;
  if Assigned(FTrayIcon.Icon) and not FTrayIcon.Icon.Empty then
    NewIcon := {%H-}Pointer(TGtk3Image(FTrayIcon.Icon.Handle).handle);
  if (NewIcon = nil) and Assigned(Application.Icon) and not Application.Icon.Empty then
    NewIcon := {%H-}Pointer(TGtk3Image(Application.Icon.Handle).handle);
  if NewIcon <> GlobalIcon then
  begin
    GlobalIcon := NewIcon;
    ForceDirectories(IconThemePath);
    FIconName := FName + '-' + IntToHex({%H-}IntPtr(GlobalIcon), SizeOf(GlobalIcon) * 2);
    if FileExists(GlobalIconPath) then
      DeleteFile(GlobalIconPath);
    GlobalIconPath := IconThemePath + FIconName + '.' + IconType;
    gdk_pixbuf_save(GlobalIcon, PChar(GlobalIconPath), IconType, nil, [nil]);
    if GlobalAppIndicator <> nil then
        app_indicator_set_icon(GlobalAppIndicator, PChar(GlobalIconPath));
  end
  else
    FIconName := FName + '-' + IntToHex({%H-}IntPtr(GlobalIcon), SizeOf(GlobalIcon) * 2);
  { Only the first created AppIndicator is functional }
  if GlobalAppIndicator = nil then
    { It seems that icons can only come from files :( }
    GlobalAppIndicator := app_indicator_new_with_path(PChar(FName), PChar(GlobalIconPath),
      APP_INDICATOR_CATEGORY_APPLICATION_STATUS, PChar(IconThemePath));
  Update;
  {$ifdef DEBUGAPPIND}
  case app_indicator_get_status(GlobalAppIndicator) of
	      APP_INDICATOR_STATUS_PASSIVE : writeln('AppInd statis is Passive');
	      APP_INDICATOR_STATUS_ACTIVE : writeln('AppInd status is Active');
	      APP_INDICATOR_STATUS_ATTENTION  : writeln('AppInd is Attention');
  else writeln('AppInd status is unknown');
  end;
  {$endif}
end;

destructor TAppIndTrayIconHandle.Destroy;
begin
  if GlobalAppIndicator <> nil then
  begin
    if GlobalAppIndicatorMenuOwner = FTrayIcon then
    begin
      GlobalDetachedMenu := PGtkWidget(app_indicator_get_menu(GlobalAppIndicator));
      if GlobalDetachedMenu <> nil then
        g_object_ref(PGObject(GlobalDetachedMenu));
      app_indicator_set_menu(GlobalAppIndicator, gtk_menu_new);
      GlobalAppIndicatorMenuOwner := nil;
    end;
    { Hide the global AppIndicator }
    app_indicator_set_status(GlobalAppIndicator, APP_INDICATOR_STATUS_PASSIVE);
  end;
  inherited Destroy;
end;

procedure TAppIndTrayIconHandle.Update;
var
  NewIcon: Pointer;
begin
  NewIcon := nil;
  if Assigned(FTrayIcon.Icon) and not FTrayIcon.Icon.Empty then
    NewIcon := {%H-}Pointer(TGTK3Image(FTrayIcon.Icon.Handle).Handle);
  if (NewIcon = nil) and Assigned(Application.Icon) and not Application.Icon.Empty then
    NewIcon := {%H-}Pointer(TGTK3Image(Application.Icon.Handle).Handle);
  if NewIcon <> GlobalIcon then
  begin
    GlobalIcon := NewIcon;
    FIconName := FName + '-' + IntToHex({%H-}IntPtr(GlobalIcon), SizeOf(GlobalIcon) * 2);
    ForceDirectories(IconThemePath);
    if FileExists(GlobalIconPath) then
      DeleteFile(GlobalIconPath);
    GlobalIconPath := IconThemePath + FIconName + '.' + IconType;
    gdk_pixbuf_save(GlobalIcon, PChar(GlobalIconPath), IconType, nil, [nil]);
    { Again it seems that icons can only come from files }
    app_indicator_set_icon(GlobalAppIndicator, PChar(GlobalIconPath));
  end;
  { It seems to me you can only set the menu once for an AppIndicator }
  if ((app_indicator_get_menu(GlobalAppIndicator) = nil) or
      (GlobalAppIndicatorMenuOwner = nil)) and (FTrayIcon.PopUpMenu <> nil) then
  begin
    //app_indicator_set_menu(GlobalAppIndicator, {%H-}PGtkMenu(FTrayIcon.PopUpMenu.Handle));
    app_indicator_set_menu(GlobalAppIndicator, {%H-}PGtkMenu(TGTK3Menu(FTrayIcon.PopUpMenu.Handle).Widget));
    GlobalAppIndicatorMenuOwner := FTrayIcon;
    if GlobalDetachedMenu <> nil then
    begin
      g_object_unref(PGObject(GlobalDetachedMenu));
      GlobalDetachedMenu := nil;
    end;
  end;
  app_indicator_set_status(GlobalAppIndicator, APP_INDICATOR_STATUS_ACTIVE);
end;

{ XAppStatusIcon, loaded at runtime from libxapp }

const
  libxapp_so = 'libxapp.so.1';

var
  xapp_loaded: Boolean = False;
  xapp_initialized: Boolean = False;
  xapp_status_icon_new: function: Pointer; cdecl;
  xapp_status_icon_set_name: procedure(icon: Pointer; name: PChar); cdecl;
  xapp_status_icon_set_icon_name: procedure(icon: Pointer; icon_name: PChar); cdecl;
  xapp_status_icon_set_tooltip_text: procedure(icon: Pointer; tooltip_text: PChar); cdecl;
  xapp_status_icon_set_visible: procedure(icon: Pointer; visible: gboolean); cdecl;
  xapp_status_icon_set_secondary_menu: procedure(icon: Pointer; menu: Pointer); cdecl;
  xapp_status_icon_any_monitors: function: gboolean; cdecl;

function Gtk3XAppStatusIconInit: Boolean;
var
  Module: HModule;

  function TryLoad(const ProcName: string; var Proc: Pointer): Boolean;
  begin
    Proc := GetProcAddress(Module, ProcName);
    Result := Proc <> nil;
  end;

begin
  if xapp_loaded then
    exit(xapp_initialized);
  xapp_loaded := True;
  Module := LoadLibrary(libxapp_so);
  if Module = 0 then
    exit(False);
  Result := TryLoad('xapp_status_icon_new', @xapp_status_icon_new) and
    TryLoad('xapp_status_icon_set_name', @xapp_status_icon_set_name) and
    TryLoad('xapp_status_icon_set_icon_name', @xapp_status_icon_set_icon_name) and
    TryLoad('xapp_status_icon_set_tooltip_text', @xapp_status_icon_set_tooltip_text) and
    TryLoad('xapp_status_icon_set_visible', @xapp_status_icon_set_visible) and
    TryLoad('xapp_status_icon_set_secondary_menu', @xapp_status_icon_set_secondary_menu) and
    TryLoad('xapp_status_icon_any_monitors', @xapp_status_icon_any_monitors);
  xapp_initialized := Result;
end;

{ TXAppTrayIconHandle }

procedure XAppButtonPressCB({%H-}icon: Pointer; x, y: gint; button, time: guint;
  {%H-}panel_position: gint; data: gpointer); cdecl;
var
  T: TXAppTrayIconHandle absolute data;
  DblTime: gint;
begin
  T.FPosition := Point(x, y);
  try
    { XApp has no double click event, so compare the press times }
    if button = 1 then
    begin
      DblTime := 400;
      g_object_get(gtk_settings_get_default, 'gtk-double-click-time', [@DblTime, nil]);
      if (T.FLastPressTime <> 0) and (time - T.FLastPressTime <= guint(DblTime)) then
      begin
        T.FLastPressTime := 0;
        if Assigned(T.FTrayIcon.OnDblClick) then
        begin
          T.FTrayIcon.OnDblClick(T.FTrayIcon);
          exit;
        end;
      end
      else
        T.FLastPressTime := time;
    end;
    if Assigned(T.FTrayIcon.OnMouseDown) then
      case button of
        1: T.FTrayIcon.OnMouseDown(T.FTrayIcon, mbLeft, [], x, y);
        2: T.FTrayIcon.OnMouseDown(T.FTrayIcon, mbMiddle, [], x, y);
        3: T.FTrayIcon.OnMouseDown(T.FTrayIcon, mbRight, [], x, y);
      end;
    { XApp pops the menu up on release, before its release signal: run OnPopup
      now, and hand XApp the current menu, as PopUpMenu may have been changed or freed }
    if button = 3 then
    begin
      if T.FTrayIcon.PopUpMenu <> nil then
        TPopupMenuAccess(T.FTrayIcon.PopUpMenu).DoPopup(T.FTrayIcon.PopUpMenu);
      T.UpdateMenu;
    end;
  except
    Application.HandleException(nil);
  end;
end;

procedure XAppButtonReleaseCB({%H-}icon: Pointer; x, y: gint; button, {%H-}time: guint;
  {%H-}panel_position: gint; data: gpointer); cdecl;
var
  T: TXAppTrayIconHandle absolute data;
begin
  T.FPosition := Point(x, y);
  try
    case button of
      1:
      begin
        if Assigned(T.FTrayIcon.OnClick) then
          T.FTrayIcon.OnClick(T.FTrayIcon);
        if Assigned(T.FTrayIcon.OnMouseUp) then
          T.FTrayIcon.OnMouseUp(T.FTrayIcon, mbLeft, [], x, y);
      end;
      2: if Assigned(T.FTrayIcon.OnMouseUp) then
          T.FTrayIcon.OnMouseUp(T.FTrayIcon, mbMiddle, [], x, y);
      3: if Assigned(T.FTrayIcon.OnMouseUp) then
          T.FTrayIcon.OnMouseUp(T.FTrayIcon, mbRight, [], x, y);
    end;
  except
    Application.HandleException(nil);
  end;
end;

constructor TXAppTrayIconHandle.Create(TrayIcon: TCustomTrayIcon);
var
  AppName: string;
begin
  inherited Create;
  FTrayIcon := TrayIcon;
  FStatusIcon := xapp_status_icon_new();
  AppName := Application.Title;
  if AppName = '' then
    AppName := ExtractFileName(Application.ExeName);
  xapp_status_icon_set_name(FStatusIcon, PChar(AppName));
  g_signal_connect(FStatusIcon, 'button-press-event', TGCallback(@XAppButtonPressCB), Self);
  g_signal_connect(FStatusIcon, 'button-release-event', TGCallback(@XAppButtonReleaseCB), Self);
  Update;
  xapp_status_icon_set_visible(FStatusIcon, True);
end;

destructor TXAppTrayIconHandle.Destroy;
begin
  g_signal_handlers_disconnect_matched(FStatusIcon, G_SIGNAL_MATCH_DATA, 0, 0, nil, nil, Self);
  xapp_status_icon_set_secondary_menu(FStatusIcon, nil);
  g_object_unref(FStatusIcon);
  if FIconPath <> '' then
    DeleteFile(FIconPath);
  inherited Destroy;
end;

procedure TXAppTrayIconHandle.Update;
var
  NewIcon: Pointer;
  OldPath: string;
begin
  NewIcon := nil;
  if Assigned(FTrayIcon.Icon) and not FTrayIcon.Icon.Empty then
    NewIcon := {%H-}Pointer(TGtk3Image(FTrayIcon.Icon.Handle).Handle);
  if (NewIcon = nil) and Assigned(Application.Icon) and not Application.Icon.Empty then
    NewIcon := {%H-}Pointer(TGtk3Image(Application.Icon.Handle).Handle);
  { XApp takes the icon as a file name, and a new name makes the panel reload
    it. Saved on every update: a new pixbuf can reuse the address of the old
    one, as in animation, so comparing pointers would miss a change. }
  OldPath := FIconPath;
  FIconPath := '';
  if NewIcon <> nil then
  begin
    ForceDirectories(IconThemePath);
    Inc(FIconCount);
    FIconPath := IconThemePath + 'xapp-' + IntToHex({%H-}PtrUInt(Self), SizeOf(Pointer) * 2) +
      '-' + IntToStr(FIconCount) + '.' + IconType;
    gdk_pixbuf_save(NewIcon, PChar(FIconPath), IconType, nil, [nil]);
  end;
  xapp_status_icon_set_icon_name(FStatusIcon, PChar(FIconPath));
  if OldPath <> '' then
    DeleteFile(OldPath);
  xapp_status_icon_set_tooltip_text(FStatusIcon, PChar(FTrayIcon.Hint));
  UpdateMenu;
end;

procedure TXAppTrayIconHandle.UpdateMenu;
var
  NewMenu: Pointer;
begin
  { XApp pops the menu up on right click, placed against the panel }
  NewMenu := nil;
  if FTrayIcon.PopUpMenu <> nil then
    NewMenu := TGtk3Menu(FTrayIcon.PopUpMenu.Handle).Widget;
  if NewMenu <> FMenu then
  begin
    { The LCL menu is still floating, and XApp would take that reference with
      g_object_ref_sink and free the menu when it lets go. Sink it here, so
      XApp only adds a reference of its own. }
    if (NewMenu <> nil) and PGtkWidget(NewMenu)^.is_floating then
      PGtkWidget(NewMenu)^.ref_sink;
    FMenu := NewMenu;
    xapp_status_icon_set_secondary_menu(FStatusIcon, FMenu);
  end;
end;

{ TAppIndWSCustomTrayIcon }

class function TGtk3WSTrayIcon.Hide(const ATrayIcon: TCustomTrayIcon): Boolean;
var
  T: TGtk3TrayIconHandle;
begin
  if ATrayIcon.Handle <> 0 then
  begin
    T := TGtk3TrayIconHandle(ATrayIcon.Handle);
    ATrayIcon.Handle := 0;
    T.Free;
  end;
  Result := True;
end;

class function TGtk3WSTrayIcon.Show(const ATrayIcon: TCustomTrayIcon): Boolean;
var
  T: TGtk3TrayIconHandle;
begin
  if ATrayIcon.Handle = 0 then
  begin
    { Prefer XApp where a panel shows its icons: it reports mouse clicks }
    if Gtk3XAppStatusIconInit and xapp_status_icon_any_monitors() then
      T := TXAppTrayIconHandle.Create(ATrayIcon)
    else if Gtk3AppIndicatorInit then
      T := TAppIndTrayIconHandle.Create(ATrayIcon)
    else
      exit(False);
    ATrayIcon.Handle := HWND(T);
  end;
  Result := True;
end;

class procedure TGtk3WSTrayIcon.InternalUpdate(const ATrayIcon: TCustomTrayIcon);
var
  T: TGtk3TrayIconHandle;
begin
  if ATrayIcon.Handle <> 0 then
  begin
    T := TGtk3TrayIconHandle(ATrayIcon.Handle);
    T.Update;
  end;
end;

class function TGtk3WSTrayIcon.GetPosition(const ATrayIcon: TCustomTrayIcon): TPoint;
begin
  { XApp gives the icon position with each click }
  if (ATrayIcon.Handle <> 0) and (TObject(ATrayIcon.Handle) is TXAppTrayIconHandle) then
    Result := TXAppTrayIconHandle(ATrayIcon.Handle).FPosition
  else
    Result := Point(0, 0);
end;

{$IFDEF UNIX}
const
  // SONAME .so.4 is the current libnotify since 2010.
  libnotify_so = 'libnotify.so.4';
  libnotify_so_unver = 'libnotify.so';

var
  notify_loaded: Boolean = False;
  notify_initialized: Boolean = False;
  notify_init: function(app_name: PChar): gboolean; cdecl;
  notify_uninit: procedure; cdecl;
  notify_notification_new: function(summary, body, icon: PChar): Pointer; cdecl;
  notify_notification_set_timeout: procedure(notification: Pointer; timeout: gint); cdecl;
  notify_notification_set_image_from_pixbuf: procedure(notification, pixbuf: Pointer); cdecl;
  notify_notification_show: function(notification: Pointer; error: PPGError): gboolean; cdecl;

function Gtk3LibNotifyInit: Boolean;
var
  Module: HModule;
  AppName: string;

  function TryLoad(const ProcName: string; var Proc: Pointer): Boolean;
  begin
    Proc := GetProcAddress(Module, ProcName);
    Result := Proc <> nil;
  end;

begin
  if notify_loaded then
    exit(notify_initialized);
  notify_loaded := True;
  Module := LoadLibrary(libnotify_so);
  if Module = 0 then
    Module := LoadLibrary(libnotify_so_unver);
  if Module = 0 then
    exit(False);
  Result := TryLoad('notify_init', @notify_init) and TryLoad('notify_uninit', @notify_uninit) and
    TryLoad('notify_notification_new', @notify_notification_new) and
    TryLoad('notify_notification_set_timeout', @notify_notification_set_timeout) and
    TryLoad('notify_notification_set_image_from_pixbuf', @notify_notification_set_image_from_pixbuf) and
    TryLoad('notify_notification_show', @notify_notification_show);
  if Result then
  begin
    AppName := Application.Title;
    if AppName = '' then
      AppName := ExtractFileName(Application.ExeName);
    Result := notify_init(PChar(AppName));
  end;
  notify_initialized := Result;
end;
{$ENDIF}

class function TGtk3WSTrayIcon.ShowBalloonHint(const ATrayIcon: TCustomTrayIcon): Boolean;
{$IFDEF UNIX}
var
  Notif: Pointer;
  Err: PGError;
  IconPxb: Pointer;
{$ENDIF}
begin
  Result := False;
  {$IFDEF UNIX}
  if not Gtk3LibNotifyInit then
    exit;
  Notif := notify_notification_new(PChar(ATrayIcon.BalloonTitle),
    PChar(ATrayIcon.BalloonHint), nil);
  if Notif = nil then
    exit;
  if Assigned(ATrayIcon.Icon) and (ATrayIcon.Icon.HandleAllocated) then
  begin
    IconPxb := Pointer(TGtk3Image(ATrayIcon.Icon.Handle).Handle);
    if IconPxb <> nil then
      notify_notification_set_image_from_pixbuf(Notif, IconPxb);
  end;
  notify_notification_set_timeout(Notif, ATrayIcon.BalloonTimeout);
  Err := nil;
  Result := notify_notification_show(Notif, @Err);
  if Assigned(Err) then
    g_error_free(Err);
  g_object_unref(Notif);
  {$ENDIF}
end;

{ AppIndicatorInit }

var
  Loaded: Boolean;
  Initialized: Boolean;

function Gtk3AppIndicatorInit: Boolean;
var
  Module: HModule;

  function TryLoad(const ProcName: string; var Proc: Pointer): Boolean;
  begin
    Proc := GetProcAddress(Module, ProcName);
    Result := Proc <> nil;
  end;

begin
  Result := False;
  if Loaded then
    Exit(Initialized);
  Loaded := True;
  if Initialized then
    Exit(True);
  Module := LoadLibrary(libappindicator_3);
  if Module = 0 then begin
    Module := LoadLibrary(LibAyatanaAppIndicator);
    if Module = 0 then begin                    // Sorry, no TrayIcon !
      {$ifdef DEBUGAPPIND}
      writeln('Failed to load an appindicator library');{$endif}
      Exit;
    end
    {$ifdef DEBUGAPPIND} else writeln('Loaded ' + LibAyatanaAppIndicator){$endif};
  end {$ifdef DEBUGAPPIND} else writeln('Loaded ' + libappindicator_3){$endif};
  Result :=
    TryLoad('app_indicator_get_type', @app_indicator_get_type) and
    TryLoad('app_indicator_new', @app_indicator_new) and
    TryLoad('app_indicator_new_with_path', @app_indicator_new_with_path) and
    TryLoad('app_indicator_set_status', @app_indicator_set_status) and
    TryLoad('app_indicator_set_attention_icon', @app_indicator_set_attention_icon) and
    TryLoad('app_indicator_set_menu', @app_indicator_set_menu) and
    TryLoad('app_indicator_set_icon', @app_indicator_set_icon) and
    TryLoad('app_indicator_set_label', @app_indicator_set_label) and
    TryLoad('app_indicator_set_icon_theme_path', @app_indicator_set_icon_theme_path) and
    TryLoad('app_indicator_set_ordering_index', @app_indicator_set_ordering_index) and
    TryLoad('app_indicator_get_id', @app_indicator_get_id) and
    TryLoad('app_indicator_get_category', @app_indicator_get_category) and
    TryLoad('app_indicator_get_status', @app_indicator_get_status) and
    TryLoad('app_indicator_get_icon', @app_indicator_get_icon) and
    TryLoad('app_indicator_get_icon_theme_path', @app_indicator_get_icon_theme_path) and
    TryLoad('app_indicator_get_attention_icon', @app_indicator_get_attention_icon) and
    TryLoad('app_indicator_get_menu', @app_indicator_get_menu) and
    TryLoad('app_indicator_get_label', @app_indicator_get_label) and
    TryLoad('app_indicator_get_label_guide', @app_indicator_get_label_guide) and
    TryLoad('app_indicator_get_ordering_index', @app_indicator_get_ordering_index);
  Initialized := Result;
end;

initialization
  GlobalAppIndicator := nil;
  GlobalAppIndicatorMenuOwner := nil;
  GlobalDetachedMenu := nil;
  GlobalIconPath := '';
  IconThemePath := '/tmp/appindicators-' + GetEnvironmentVariable('USER') + '-' +
    IntToHex(GetProcessID, SizeOf(SizeUInt) * 2) + '/';

finalization
  if FileExists(GlobalIconPath) then
    DeleteFile(GlobalIconPath);
  if GlobalAppIndicator <> nil then
    g_object_unref(GlobalAppIndicator);
  {$IFDEF UNIX}
  if notify_initialized and Assigned(notify_uninit) then
    notify_uninit;
  {$ENDIF}
end.
