;;; ============================================================
;;; 複数印刷_MP.lsp   コマンド: MP
;;;  1枚目の印刷範囲(2点)+ピッチ+枚数 で複数の枠を作り、
;;;  PUBLISHのように「設定画面を1回だけ」出して一括印刷する。
;;;  ・設定画面は PowerShell(WPF) 製のマテリアル風UI
;;;    (ウィンドウの端をドラッグでサイズ変更 / F11で全画面 /
;;;     Ctrl+ホイールで拡大縮小 / Alt+ホイールで透明度 /
;;;     大きさ・位置・拡大率・透明度を記憶)
;;;  ・印刷の順番を図で選択(8パターン+往復)。枠の番号付き図
;;;  ・図の枠をクリックして「n枚目」を選び、1枚ずつ印刷プレビュー
;;;  ・「ファイルに出力」でPDF等を 名前_001, _002... で連番保存
;;;  ・前回の設定(印刷範囲・ピッチ・枚数・設定画面の内容)を記憶
;;;  ※ ActiveX(COM)の印刷機能を使用。印刷範囲は「窓」(WCS座標)。
;;; ============================================================
(vl-load-com)

;; 読み込み直したときは、既定値(用紙・デバイス含む)から始める
(setq *mlpInit* nil *mlpPap* nil *mlpDev* nil)

;; ---------- ユーティリティ ----------
(defun mlp:lv (v) (vlax-safearray->list (vlax-variant-value v)))

(defun mlp:idx (item lst def / p)
  (if (and item (setq p (vl-position item lst))) p def))

(defun mlp:v2 (p / a)
  (setq a (vlax-make-safearray vlax-vbDouble '(0 . 1)))
  (vlax-safearray-fill a (list (float (car p)) (float (cadr p))))
  (vlax-make-variant a))

;; 成功すれば (結果) のリスト、エラーなら nil
(defun mlp:try (fn args / r)
  (setq r (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p r)
      (progn
        (princ (strcat "\n  ※ " (vl-princ-to-string fn) " : "
                       (vl-catch-all-error-message r)))
        nil)
      (list r)))

;; AutoLISPの or は値を返さない(T/nil)ため、「a が nil なら b」用
(defun mlp:nz (a b) (if a a b))

(defun mlp:pad (n w / s)
  (setq s (itoa n))
  (while (< (strlen s) w) (setq s (strcat "0" s)))
  s)

(defun mlp:ext (dev / d)
  (setq d (strcase dev))
  (cond ((vl-string-search "PDF"  d) ".pdf")
        ((vl-string-search "PNG"  d) ".png")
        ((vl-string-search "JPEG" d) ".jpg")
        ((vl-string-search "JPG"  d) ".jpg")
        ((vl-string-search "DWF"  d) ".dwf")
        (t ".plt")))

;; ---------- 印刷順序 ----------
;; corner: 0=左下 1=左上 2=右下 3=右上(開始位置)
;; dir   : 0=横に進む(行ごと) 1=縦に進む(列ごと)
;; snake : T なら往復(ジグザグ)
;; 戻り値: (列 . 行) のリスト。列は左=0、行は下=0
(defun mlp:order (nx ny corner dir snake / right top no ni o k rev col row res goR goD)
  (setq right (member corner '(0 1))
        top   (member corner '(1 3))
        no    (if (= dir 0) ny nx)
        ni    (if (= dir 0) nx ny)
        o 0
        res '())
  (repeat no
    (setq rev (and snake (= (rem o 2) 1))
          k 0)
    (repeat ni
      (if (= dir 0)
          (progn
            (setq goR (if rev (not right) right))
            (setq col (if goR k (- nx 1 k))
                  row (if top (- ny 1 o) o)))
          (progn
            (setq goD (if rev (not top) top))
            (setq row (if goD (- ny 1 k) k)
                  col (if right o (- nx 1 o)))))
      (setq res (cons (cons col row) res))
      (setq k (1+ k)))
    (setq o (1+ o)))
  (reverse res))

(defun mlp:mkframes (q1 dx dy w h nx ny / seq)
  (setq seq (mlp:order nx ny (rem *mlpPat* 4) (/ *mlpPat* 4) *mlpSnk*))
  (mapcar '(lambda (c / p)
             (setq p (list (+ (car q1) (* (car c) dx))
                           (+ (cadr q1) (* (cdr c) dy))))
             (list p (list (+ (car p) w) (+ (cadr p) h))))
          seq))

;; ---------- UI本体(PowerShell/WPF)を一時ファイルへ書き出す ----------
(defun mlp:ps0 (fh)
  (foreach s
    '("param([string]$Cfg,[string]$Res)"
      "$ErrorActionPreference='Stop'"
      "Add-Type -AssemblyName PresentationFramework"
      "Add-Type -AssemblyName PresentationCore"
      "Add-Type -AssemblyName WindowsBase"
      "Add-Type -AssemblyName System.Windows.Forms"
      "Add-Type -TypeDefinition @'"
      "using System;"
      "using System.Runtime.InteropServices;"
      "public static class MpWin {"
      "  [DllImport(\"user32.dll\")] public static extern bool ReleaseCapture();"
      "  [DllImport(\"user32.dll\")] public static extern IntPtr SendMessage(IntPtr h, int m, IntPtr w, IntPtr l);"
      "  public static void Resize(IntPtr h, int d) { ReleaseCapture(); SendMessage(h, 0x112, (IntPtr)(0xF000 + d), IntPtr.Zero); }"
      "}"
      "'@"
      "$global:enc=[System.Text.Encoding]::GetEncoding(932)"
      "$global:inv=[System.Globalization.CultureInfo]::InvariantCulture"
      "$global:S=@{}"
      "$global:devs=@()"
      "$global:paps=@()"
      "$global:ctbs=@()"
      "$global:cells=@()"
      "$global:thumbs=@()"
      "$global:ready=$false"
      "$global:maxd=$false"
      "$global:rb=@(0,0,0,0)"
      "function global:MpS([string]$k){ if($global:S.ContainsKey($k)){ return [string]$global:S[$k] }; return '' }"
      "function global:MpD([string]$k,[double]$d){ $v=MpS $k; if($v -ne ''){ return [double]::Parse($v,$global:inv) }; return $d }"
      "function global:MpI([string]$k,[int]$d){ return [int](MpD $k $d) }"
      "function global:MpFm([double]$v){ return $v.ToString('0.###',$global:inv) }"
      "function global:MpBr([string]$c){ $cv=New-Object System.Windows.Media.BrushConverter; return $cv.ConvertFromString($c) }"
      "$tab=[char]9"
      "foreach($ln in [System.IO.File]::ReadAllLines($Cfg,$global:enc)){"
      "  if($ln.Length -eq 0){ continue }"
      "  $p=$ln.Split($tab)"
      "  $v=''"
      "  if($p.Length -gt 1){ $v=$p[1] }"
      "  switch($p[0]){"
      "    'DEV' { $global:devs+=$v }"
      "    'PAP' { $global:paps+=,@($p[1],$p[2]) }"
      "    'CTB' { $global:ctbs+=$v }"
      "    default { $global:S[$p[0]]=$v }"
      "  }"
      "}"
      "$global:nx=MpI 'NX' 1"
      "$global:ny=MpI 'NY' 1"
      "$global:fw=MpD 'FW' 100"
      "$global:fh=MpD 'FH' 100"
      "$global:q1x=MpD 'Q1X' 0"
      "$global:q1y=MpD 'Q1Y' 0"
      "$global:dx=MpD 'DX' 100"
      "$global:dy=MpD 'DY' 100"
      "$global:pat=MpI 'PAT' 0"
      "$global:snk=((MpS 'SNK') -eq '1')"
      "$global:sel=MpI 'PREV' 1"
      "$global:zoom=MpD 'ZOOM' 1"
      "$global:opa=MpD 'OPA' 1"
      "$xaml=@'"
      "<Window xmlns='http://schemas.microsoft.com/winfx/2006/xaml/presentation'"
      "        xmlns:x='http://schemas.microsoft.com/winfx/2006/xaml'"
      "        Title='複数印刷' Width='1040' Height='720' MinWidth='860' MinHeight='580'"
      "        WindowStartupLocation='CenterScreen' WindowStyle='None' ResizeMode='CanResize'"
      "        AllowsTransparency='True' Background='Transparent' FontFamily='Yu Gothic UI, Meiryo UI, Segoe UI' FontSize='12'"
      "        UseLayoutRounding='True' SnapsToDevicePixels='True'"
      "        TextOptions.TextFormattingMode='Display' TextOptions.TextRenderingMode='ClearType'>"
      "  <Window.Resources>"
      "    <Style x:Key='Card' TargetType='Border'>"
      "      <Setter Property='Background' Value='#EBFFFFFF'/>"
      "      <Setter Property='CornerRadius' Value='10'/>"
      "      <Setter Property='Padding' Value='16'/>")
    (write-line s fh)))

(defun mlp:ps1 (fh)
  (foreach s
    '("      <Setter Property='Margin' Value='0,0,0,12'/>"
      "      <Setter Property='BorderBrush' Value='#2E3F51B5'/>"
      "      <Setter Property='BorderThickness' Value='1,1,1,2'/>"
      "    </Style>"
      "    <Style x:Key='Cap' TargetType='TextBlock'>"
      "      <Setter Property='FontSize' Value='13'/>"
      "      <Setter Property='FontWeight' Value='SemiBold'/>"
      "      <Setter Property='Foreground' Value='#3949AB'/>"
      "      <Setter Property='Margin' Value='0,0,0,4'/>"
      "    </Style>"
      "    <Style x:Key='Lbl' TargetType='TextBlock'>"
      "      <Setter Property='FontSize' Value='11'/>"
      "      <Setter Property='Foreground' Value='#757575'/>"
      "      <Setter Property='Margin' Value='0,10,0,3'/>"
      "    </Style>"
      "    <Style x:Key='BtnIcon' TargetType='Button'>"
      "      <Setter Property='Template'>"
      "        <Setter.Value>"
      "          <ControlTemplate TargetType='Button'>"
      "            <Border x:Name='bd' Width='50' Height='52' Background='Transparent'>"
      "              <ContentPresenter HorizontalAlignment='Center' VerticalAlignment='Center'/>"
      "            </Border>"
      "            <ControlTemplate.Triggers>"
      "              <Trigger Property='IsMouseOver' Value='True'><Setter TargetName='bd' Property='Background' Value='#33FFFFFF'/></Trigger>"
      "            </ControlTemplate.Triggers>"
      "          </ControlTemplate>"
      "        </Setter.Value>"
      "      </Setter>"
      "    </Style>"
      "    <Style x:Key='BtnRaised' TargetType='Button'>"
      "      <Setter Property='Foreground' Value='White'/>"
      "      <Setter Property='FontWeight' Value='SemiBold'/>"
      "      <Setter Property='Cursor' Value='Hand'/>"
      "      <Setter Property='Template'>"
      "        <Setter.Value>"
      "          <ControlTemplate TargetType='Button'>"
      "            <Grid>"
      "              <Border x:Name='sh' Background='#283593' CornerRadius='4' Margin='0,2,0,-2'/>"
      "              <Border x:Name='bd' Background='#3F51B5' CornerRadius='4' Padding='24,9'>"
      "                <ContentPresenter HorizontalAlignment='Center' VerticalAlignment='Center'/>"
      "              </Border>"
      "            </Grid>"
      "            <ControlTemplate.Triggers>"
      "              <Trigger Property='IsMouseOver' Value='True'><Setter TargetName='bd' Property='Background' Value='#5C6BC0'/></Trigger>"
      "              <Trigger Property='IsPressed' Value='True'><Setter TargetName='bd' Property='Background' Value='#303F9F'/></Trigger>"
      "            </ControlTemplate.Triggers>"
      "          </ControlTemplate>"
      "        </Setter.Value>"
      "      </Setter>"
      "    </Style>"
      "    <Style x:Key='BtnOutline' TargetType='Button'>"
      "      <Setter Property='Foreground' Value='#3F51B5'/>"
      "      <Setter Property='FontWeight' Value='SemiBold'/>"
      "      <Setter Property='Cursor' Value='Hand'/>"
      "      <Setter Property='Template'>"
      "        <Setter.Value>"
      "          <ControlTemplate TargetType='Button'>"
      "            <Border x:Name='bd' Background='#CCFFFFFF' BorderBrush='#3F51B5' BorderThickness='1.5' CornerRadius='4' Padding='16,7'>"
      "              <ContentPresenter HorizontalAlignment='Center' VerticalAlignment='Center'/>"
      "            </Border>"
      "            <ControlTemplate.Triggers>"
      "              <Trigger Property='IsMouseOver' Value='True'><Setter TargetName='bd' Property='Background' Value='#E8EAF6'/></Trigger>"
      "            </ControlTemplate.Triggers>"
      "          </ControlTemplate>"
      "        </Setter.Value>"
      "      </Setter>"
      "    </Style>"
      "    <Style x:Key='BtnText' TargetType='Button'>"
      "      <Setter Property='Foreground' Value='#3F51B5'/>"
      "      <Setter Property='FontWeight' Value='SemiBold'/>")
    (write-line s fh)))

(defun mlp:ps2 (fh)
  (foreach s
    '("      <Setter Property='Cursor' Value='Hand'/>"
      "      <Setter Property='Template'>"
      "        <Setter.Value>"
      "          <ControlTemplate TargetType='Button'>"
      "            <Border x:Name='bd' Background='Transparent' CornerRadius='4' Padding='14,8'>"
      "              <ContentPresenter HorizontalAlignment='Center' VerticalAlignment='Center'/>"
      "            </Border>"
      "            <ControlTemplate.Triggers>"
      "              <Trigger Property='IsMouseOver' Value='True'><Setter TargetName='bd' Property='Background' Value='#E8EAF6'/></Trigger>"
      "            </ControlTemplate.Triggers>"
      "          </ControlTemplate>"
      "        </Setter.Value>"
      "      </Setter>"
      "    </Style>"
      "    <Style x:Key='Chip' TargetType='RadioButton'>"
      "      <Setter Property='Foreground' Value='#424242'/>"
      "      <Setter Property='Cursor' Value='Hand'/>"
      "      <Setter Property='Template'>"
      "        <Setter.Value>"
      "          <ControlTemplate TargetType='RadioButton'>"
      "            <Border x:Name='bd' CornerRadius='15' BorderThickness='1' BorderBrush='#BDBDBD' Background='#CCFFFFFF' Padding='15,5' Margin='0,0,6,0'>"
      "              <ContentPresenter HorizontalAlignment='Center'/>"
      "            </Border>"
      "            <ControlTemplate.Triggers>"
      "              <Trigger Property='IsMouseOver' Value='True'><Setter TargetName='bd' Property='BorderBrush' Value='#7986CB'/></Trigger>"
      "              <Trigger Property='IsChecked' Value='True'>"
      "                <Setter TargetName='bd' Property='Background' Value='#E8EAF6'/>"
      "                <Setter TargetName='bd' Property='BorderBrush' Value='#3F51B5'/>"
      "                <Setter Property='Foreground' Value='#283593'/>"
      "              </Trigger>"
      "            </ControlTemplate.Triggers>"
      "          </ControlTemplate>"
      "        </Setter.Value>"
      "      </Setter>"
      "    </Style>"
      "    <Style x:Key='Switch' TargetType='CheckBox'>"
      "      <Setter Property='Cursor' Value='Hand'/>"
      "      <Setter Property='Template'>"
      "        <Setter.Value>"
      "          <ControlTemplate TargetType='CheckBox'>"
      "            <StackPanel Orientation='Horizontal' Background='Transparent'>"
      "              <Grid Width='38' Height='20' Margin='0,0,10,0'>"
      "                <Border x:Name='tr' CornerRadius='10' Background='#BDBDBD'/>"
      "                <Ellipse x:Name='th' Width='16' Height='16' Fill='White' HorizontalAlignment='Left' Margin='2,0,0,0'/>"
      "              </Grid>"
      "              <ContentPresenter VerticalAlignment='Center'/>"
      "            </StackPanel>"
      "            <ControlTemplate.Triggers>"
      "              <Trigger Property='IsChecked' Value='True'>"
      "                <Setter TargetName='tr' Property='Background' Value='#3F51B5'/>"
      "                <Setter TargetName='th' Property='HorizontalAlignment' Value='Right'/>"
      "                <Setter TargetName='th' Property='Margin' Value='0,0,2,0'/>"
      "              </Trigger>"
      "            </ControlTemplate.Triggers>"
      "          </ControlTemplate>"
      "        </Setter.Value>"
      "      </Setter>"
      "    </Style>"
      "    <Style TargetType='TextBox'>"
      "      <Setter Property='Template'>"
      "        <Setter.Value>"
      "          <ControlTemplate TargetType='TextBox'>"
      "            <Border x:Name='bd' BorderBrush='#9E9E9E' BorderThickness='0,0,0,1' Background='#B3F2F3F8' CornerRadius='4,4,0,0' Padding='8,6'>"
      "              <ScrollViewer x:Name='PART_ContentHost'/>"
      "            </Border>"
      "            <ControlTemplate.Triggers>"
      "              <Trigger Property='IsKeyboardFocused' Value='True'>"
      "                <Setter TargetName='bd' Property='BorderBrush' Value='#3F51B5'/>"
      "                <Setter TargetName='bd' Property='BorderThickness' Value='0,0,0,2'/>"
      "              </Trigger>")
    (write-line s fh)))

(defun mlp:ps3 (fh)
  (foreach s
    '("              <Trigger Property='IsEnabled' Value='False'><Setter Property='Opacity' Value='0.45'/></Trigger>"
      "            </ControlTemplate.Triggers>"
      "          </ControlTemplate>"
      "        </Setter.Value>"
      "      </Setter>"
      "    </Style>"
      "  </Window.Resources>"
      "  <Grid>"
      "  <Border x:Name='Frame' CornerRadius='12' BorderBrush='#99FFFFFF' BorderThickness='1'>"
      "    <Border.Background>"
      "      <LinearGradientBrush StartPoint='0,0' EndPoint='1,1'>"
      "        <GradientStop Color='#EAF2F4FF' Offset='0'/>"
      "        <GradientStop Color='#E6E6EAFA' Offset='0.55'/>"
      "        <GradientStop Color='#E8EDE6F7' Offset='1'/>"
      "      </LinearGradientBrush>"
      "    </Border.Background>"
      "    <Grid x:Name='Root'>"
      "      <Grid.RowDefinitions>"
      "        <RowDefinition Height='52'/>"
      "        <RowDefinition Height='*'/>"
      "        <RowDefinition Height='Auto'/>"
      "      </Grid.RowDefinitions>"
      "      <Border x:Name='Header' Grid.Row='0' CornerRadius='12,12,0,0'>"
      "        <Border.Background>"
      "          <LinearGradientBrush StartPoint='0,0' EndPoint='1,0'>"
      "            <GradientStop Color='#F03F51B5' Offset='0'/>"
      "            <GradientStop Color='#F07986CB' Offset='1'/>"
      "          </LinearGradientBrush>"
      "        </Border.Background>"
      "        <Grid>"
      "          <StackPanel Orientation='Horizontal' VerticalAlignment='Center' Margin='20,0,0,0'>"
      "            <TextBlock Text='複数印刷' Foreground='White' FontSize='18' FontWeight='SemiBold'/>"
      "            <Border Background='#5C6BC0' CornerRadius='10' Padding='8,1' Margin='12,2,0,0' VerticalAlignment='Center'>"
      "              <TextBlock Text='MP' Foreground='White' FontSize='11'/>"
      "            </Border>"
      "            <TextBlock x:Name='TxtSub' Foreground='#C5CAE9' FontSize='12' Margin='18,2,0,0' VerticalAlignment='Center'/>"
      "          </StackPanel>"
      "          <StackPanel Orientation='Horizontal' HorizontalAlignment='Right'>"
      "            <Button x:Name='BtnMax' Style='{StaticResource BtnIcon}'>"
      "              <Path Data='M0,0 L11,0 L11,11 L0,11 Z' Stroke='White' StrokeThickness='1.4'/>"
      "            </Button>"
      "            <Button x:Name='BtnClose' Style='{StaticResource BtnIcon}'>"
      "              <Path Data='M0,0 L11,11 M11,0 L0,11' Stroke='White' StrokeThickness='1.6'/>"
      "            </Button>"
      "          </StackPanel>"
      "        </Grid>"
      "      </Border>"
      "      <Grid Grid.Row='1' Margin='16,16,16,4'>"
      "        <Grid.ColumnDefinitions>"
      "          <ColumnDefinition Width='0.9*' MinWidth='320'/>"
      "          <ColumnDefinition Width='14'/>"
      "          <ColumnDefinition Width='1.4*' MinWidth='400'/>"
      "        </Grid.ColumnDefinitions>"
      "        <ScrollViewer Grid.Column='0' VerticalScrollBarVisibility='Auto'>"
      "          <StackPanel Margin='0,0,6,0'>"
      "            <Border Style='{StaticResource Card}'>"
      "              <StackPanel>"
      "                <TextBlock Style='{StaticResource Cap}' Text='プリンタと用紙'/>"
      "                <TextBlock Style='{StaticResource Lbl}' Text='プリンタ/プロッタ'/>"
      "                <ComboBox x:Name='CbDev' Height='32'/>"
      "                <TextBlock Style='{StaticResource Lbl}' Text='用紙サイズ'/>"
      "                <ComboBox x:Name='CbPap' Height='32'/>"
      "                <TextBlock Style='{StaticResource Lbl}' Text='印刷スタイル'/>"
      "                <ComboBox x:Name='CbCtb' Height='32'/>"
      "              </StackPanel>"
      "            </Border>"
      "            <Border Style='{StaticResource Card}'>"
      "              <StackPanel>"
      "                <TextBlock Style='{StaticResource Cap}' Text='向きと尺度'/>"
      "                <TextBlock Style='{StaticResource Lbl}' Text='用紙の向き'/>")
    (write-line s fh)))

(defun mlp:ps4 (fh)
  (foreach s
    '("                <WrapPanel>"
      "                  <RadioButton x:Name='Ori0' GroupName='ori' Style='{StaticResource Chip}' Content='自動'/>"
      "                  <RadioButton x:Name='Ori1' GroupName='ori' Style='{StaticResource Chip}' Content='縦'/>"
      "                  <RadioButton x:Name='Ori2' GroupName='ori' Style='{StaticResource Chip}' Content='横'/>"
      "                </WrapPanel>"
      "                <TextBlock Style='{StaticResource Lbl}' Text='尺度'/>"
      "                <WrapPanel>"
      "                  <RadioButton x:Name='Fit' GroupName='scl' Style='{StaticResource Chip}' Content='用紙にフィット'/>"
      "                  <RadioButton x:Name='Cus' GroupName='scl' Style='{StaticResource Chip}' Content='1 :'/>"
      "                  <TextBox x:Name='TbScl' Width='80' VerticalAlignment='Center'/>"
      "                </WrapPanel>"
      "                <CheckBox x:Name='ChkCtr' Style='{StaticResource Switch}' Content='印刷の中心' Margin='0,16,0,0'/>"
      "              </StackPanel>"
      "            </Border>"
      "            <Border Style='{StaticResource Card}'>"
      "              <StackPanel>"
      "                <TextBlock Style='{StaticResource Cap}' Text='出力'/>"
      "                <CheckBox x:Name='ChkTof' Style='{StaticResource Switch}' Content='ファイルに出力 (PDFなど)' Margin='0,4,0,0'/>"
      "                <TextBlock Style='{StaticResource Lbl}' Text='出力フォルダ'/>"
      "                <Grid>"
      "                  <Grid.ColumnDefinitions>"
      "                    <ColumnDefinition Width='*'/>"
      "                    <ColumnDefinition Width='Auto'/>"
      "                  </Grid.ColumnDefinitions>"
      "                  <TextBox x:Name='TbFld'/>"
      "                  <Button x:Name='BtnBrowse' Grid.Column='1' Style='{StaticResource BtnText}' Content='...' Margin='6,0,0,0'/>"
      "                </Grid>"
      "                <TextBlock Style='{StaticResource Lbl}' Text='ファイル名'/>"
      "                <TextBox x:Name='TbBase'/>"
      "                <TextBlock x:Name='TxtHint' Foreground='#9E9E9E' FontSize='11' Margin='0,6,0,0'/>"
      "              </StackPanel>"
      "            </Border>"
      "          </StackPanel>"
      "        </ScrollViewer>"
      "        <Grid Grid.Column='2'>"
      "          <Grid.RowDefinitions>"
      "            <RowDefinition Height='Auto'/>"
      "            <RowDefinition Height='*'/>"
      "          </Grid.RowDefinitions>"
      "          <Border Grid.Row='0' Style='{StaticResource Card}'>"
      "            <StackPanel>"
      "              <TextBlock Style='{StaticResource Cap}' Text='印刷の順番 (クリックで選択)'/>"
      "              <UniformGrid x:Name='PatGrid' Columns='4' Rows='2'/>"
      "              <Grid Margin='0,10,0,0'>"
      "                <CheckBox x:Name='ChkSnk' Style='{StaticResource Switch}' Content='往復 (ジグザグ) に進む' HorizontalAlignment='Left'/>"
      "                <StackPanel Orientation='Horizontal' HorizontalAlignment='Right' VerticalAlignment='Center'>"
      "                  <Ellipse Width='10' Height='10' Fill='#43A047' Margin='0,0,4,0'/>"
      "                  <TextBlock Text='開始' Foreground='#616161' Margin='0,0,12,0'/>"
      "                  <Ellipse Width='10' Height='10' Fill='#E53935' Margin='0,0,4,0'/>"
      "                  <TextBlock Text='終了' Foreground='#616161'/>"
      "                </StackPanel>"
      "              </Grid>"
      "            </StackPanel>"
      "          </Border>"
      "          <Border Grid.Row='1' Style='{StaticResource Card}'>"
      "            <Grid>"
      "              <Grid.RowDefinitions>"
      "                <RowDefinition Height='Auto'/>"
      "                <RowDefinition Height='*'/>"
      "              </Grid.RowDefinitions>"
      "              <StackPanel Orientation='Horizontal'>"
      "                <TextBlock Style='{StaticResource Cap}' Text='プレビュー'/>"
      "                <TextBlock Text='  枠をクリックで枚数を選択 / ダブルクリックで印刷プレビュー' Foreground='#9E9E9E' FontSize='11' Margin='0,2,0,0'/>"
      "              </StackPanel>"
      "              <Border x:Name='CvBorder' Grid.Row='1' Background='#B3FFFFFF' BorderBrush='#33303F9F' BorderThickness='1' CornerRadius='6' ClipToBounds='True' MinHeight='160'>"
      "                <Canvas x:Name='Cv' Background='Transparent' ClipToBounds='True'/>"
      "              </Border>"
      "            </Grid>"
      "          </Border>"
      "        </Grid>")
    (write-line s fh)))

(defun mlp:ps5 (fh)
  (foreach s
    '("      </Grid>"
      "      <Border Grid.Row='2' Background='#E8FFFFFF' BorderBrush='#2E3F51B5' BorderThickness='0,1,0,0' CornerRadius='0,0,12,12' Padding='20,10'>"
      "        <Grid>"
      "          <Grid.ColumnDefinitions>"
      "            <ColumnDefinition Width='Auto'/>"
      "            <ColumnDefinition Width='*'/>"
      "            <ColumnDefinition Width='Auto'/>"
      "          </Grid.ColumnDefinitions>"
      "          <StackPanel Grid.Column='0' Orientation='Horizontal' VerticalAlignment='Center'>"
      "            <Button x:Name='BtnPrevSheet' Style='{StaticResource BtnText}' Content='&lt;' Width='38'/>"
      "            <StackPanel Margin='6,0' VerticalAlignment='Center' MinWidth='130'>"
      "              <TextBlock x:Name='TxtSel' FontSize='15' FontWeight='SemiBold' Foreground='#283593'/>"
      "              <TextBlock x:Name='TxtRange' FontSize='10' Foreground='#757575'/>"
      "            </StackPanel>"
      "            <Button x:Name='BtnNextSheet' Style='{StaticResource BtnText}' Content='&gt;' Width='38'/>"
      "            <Button x:Name='BtnPreview' Style='{StaticResource BtnOutline}' Margin='14,0,0,0'/>"
      "          </StackPanel>"
      "          <TextBlock x:Name='TxtErr' Grid.Column='1' Foreground='#D32F2F' VerticalAlignment='Center' Margin='20,0' TextWrapping='Wrap'/>"
      "          <StackPanel Grid.Column='2' Orientation='Horizontal' VerticalAlignment='Center'>"
      "            <TextBlock x:Name='TxtInfo' Foreground='#616161' VerticalAlignment='Center' Margin='0,0,20,0'/>"
      "            <Button x:Name='BtnCancel' Style='{StaticResource BtnText}' Content='キャンセル' Margin='0,0,10,0'/>"
      "            <Button x:Name='BtnOk' Style='{StaticResource BtnRaised}' Content='印刷開始'/>"
      "          </StackPanel>"
      "        </Grid>"
      "      </Border>"
      "    </Grid>"
      "  </Border>"
      "  <Rectangle Tag='1' Cursor='SizeWE' Fill='Transparent' HorizontalAlignment='Left' Width='6' Margin='0,14,0,14'/>"
      "  <Rectangle Tag='2' Cursor='SizeWE' Fill='Transparent' HorizontalAlignment='Right' Width='6' Margin='0,14,0,14'/>"
      "  <Rectangle Tag='3' Cursor='SizeNS' Fill='Transparent' VerticalAlignment='Top' Height='6' Margin='14,0,14,0'/>"
      "  <Rectangle Tag='6' Cursor='SizeNS' Fill='Transparent' VerticalAlignment='Bottom' Height='6' Margin='14,0,14,0'/>"
      "  <Rectangle Tag='4' Cursor='SizeNWSE' Fill='Transparent' HorizontalAlignment='Left' VerticalAlignment='Top' Width='14' Height='14'/>"
      "  <Rectangle Tag='5' Cursor='SizeNESW' Fill='Transparent' HorizontalAlignment='Right' VerticalAlignment='Top' Width='14' Height='14'/>"
      "  <Rectangle Tag='7' Cursor='SizeNESW' Fill='Transparent' HorizontalAlignment='Left' VerticalAlignment='Bottom' Width='14' Height='14'/>"
      "  <Rectangle Tag='8' Cursor='SizeNWSE' Fill='Transparent' HorizontalAlignment='Right' VerticalAlignment='Bottom' Width='14' Height='14'/>"
      "  </Grid>"
      "</Window>"
      "'@"
      "function global:MpOrder([int]$nx,[int]$ny,[int]$corner,[int]$dir,[bool]$snk){"
      "  $right=($corner -eq 0 -or $corner -eq 1)"
      "  $top=($corner -eq 1 -or $corner -eq 3)"
      "  if($dir -eq 0){ $no=$ny; $ni=$nx } else { $no=$nx; $ni=$ny }"
      "  $res=New-Object System.Collections.ArrayList"
      "  for($o=0;$o -lt $no;$o++){"
      "    $rev=($snk -and (($o % 2) -eq 1))"
      "    for($k=0;$k -lt $ni;$k++){"
      "      if($dir -eq 0){"
      "        $goR=$right; if($rev){ $goR=(-not $right) }"
      "        if($goR){ $col=$k } else { $col=$nx-1-$k }"
      "        if($top){ $row=$ny-1-$o } else { $row=$o }"
      "      } else {"
      "        $goD=$top; if($rev){ $goD=(-not $top) }"
      "        if($goD){ $row=$ny-1-$k } else { $row=$k }"
      "        if($right){ $col=$o } else { $col=$nx-1-$o }"
      "      }"
      "      [void]$res.Add(@($col,$row))"
      "    }"
      "  }"
      "  return ,$res"
      "}"
      "function global:MpExt([string]$d){"
      "  $u=$d.ToUpper()"
      "  if($u.Contains('PDF')){ return '.pdf' }"
      "  if($u.Contains('PNG')){ return '.png' }"
      "  if($u.Contains('JPEG') -or $u.Contains('JPG')){ return '.jpg' }"
      "  if($u.Contains('DWF')){ return '.dwf' }"
      "  return '.plt'"
      "}"
      "function global:MpFindPdf {"
      "  $r=-1")
    (write-line s fh)))

(defun mlp:ps6 (fh)
  (foreach s
    '("  for($i=0;$i -lt $global:devs.Count;$i++){ if($r -lt 0 -and ([string]$global:devs[$i]).ToUpper().Contains('DWG TO PDF')){ $r=$i } }"
      "  for($i=0;$i -lt $global:devs.Count;$i++){ if($r -lt 0 -and ([string]$global:devs[$i]).ToUpper().Contains('PDF')){ $r=$i } }"
      "  return $r"
      "}"
      "function global:MpResize([int]$d){"
      "  $h=(New-Object System.Windows.Interop.WindowInteropHelper $global:win).Handle"
      "  [MpWin]::Resize($h,$d)"
      "}"
      "function global:MpToggleMax {"
      "  $w=$global:win"
      "  if($global:maxd){"
      "    $w.Left=$global:rb[0]; $w.Top=$global:rb[1]; $w.Width=$global:rb[2]; $w.Height=$global:rb[3]"
      "    $global:maxd=$false"
      "    $global:ctl.Frame.CornerRadius=(New-Object System.Windows.CornerRadius -ArgumentList 12)"
      "  } else {"
      "    $global:rb=@($w.Left,$w.Top,$w.Width,$w.Height)"
      "    $wa=[System.Windows.SystemParameters]::WorkArea"
      "    $w.Left=$wa.Left; $w.Top=$wa.Top; $w.Width=$wa.Width; $w.Height=$wa.Height"
      "    $global:maxd=$true"
      "    $global:ctl.Frame.CornerRadius=(New-Object System.Windows.CornerRadius -ArgumentList 0)"
      "  }"
      "}"
      "function global:MpErr([string]$m){ $global:ctl.TxtErr.Text=$m }"
      "function global:MpDraw($cv,[double]$W,[double]$H,[int]$nx,[int]$ny,[int]$corner,[int]$dir,[bool]$snk,[bool]$big,[int]$selk,[double]$ratio){"
      "  $cv.Children.Clear()"
      "  if($big){ $global:cells=@() }"
      "  if($W -lt 24 -or $H -lt 24){ return }"
      "  if($big){ $m=18.0; $g=10.0 } else { $m=6.0; $g=4.0 }"
      "  $cwm=($W-2*$m-($nx-1)*$g)/$nx"
      "  $chm=($H-2*$m-($ny-1)*$g)/$ny"
      "  $cw=[Math]::Min($cwm,$chm*$ratio)"
      "  if($cw -lt 4){ $cw=4 }"
      "  $ch=$cw/$ratio"
      "  $gw=$nx*$cw+($nx-1)*$g"
      "  $gh=$ny*$ch+($ny-1)*$g"
      "  $ox=($W-$gw)/2"
      "  $oy=($H-$gh)/2"
      "  $ord=MpOrder $nx $ny $corner $dir $snk"
      "  $pts=New-Object System.Collections.ArrayList"
      "  $k=0"
      "  foreach($c in $ord){"
      "    $k++"
      "    $x=$ox+$c[0]*($cw+$g)"
      "    $y=$oy+($ny-1-$c[1])*($ch+$g)"
      "    $r=New-Object System.Windows.Shapes.Rectangle"
      "    $r.Width=$cw"
      "    $r.Height=$ch"
      "    $r.RadiusX=4"
      "    $r.RadiusY=4"
      "    if($big -and $k -eq $selk){"
      "      $r.Fill=(MpBr '#E8EAF6'); $r.Stroke=(MpBr '#3F51B5'); $r.StrokeThickness=2.5"
      "    } else {"
      "      $r.Fill=(MpBr '#FFFFFF'); $r.Stroke=(MpBr '#9FA8DA'); $r.StrokeThickness=1.2"
      "    }"
      "    [System.Windows.Controls.Canvas]::SetLeft($r,$x)"
      "    [System.Windows.Controls.Canvas]::SetTop($r,$y)"
      "    [void]$cv.Children.Add($r)"
      "    [void]$pts.Add(@(($x+$cw/2),($y+$ch/2)))"
      "    if($big){ $global:cells+=,@($x,$y,$cw,$ch,$k) }"
      "  }"
      "  if($pts.Count -gt 1){"
      "    $pl=New-Object System.Windows.Shapes.Polyline"
      "    $pl.Stroke=(MpBr '#5C6BC0')"
      "    if($big){ $pl.StrokeThickness=2.2 } else { $pl.StrokeThickness=1.5 }"
      "    $pl.StrokeLineJoin='Round'"
      "    $pc=New-Object System.Windows.Media.PointCollection"
      "    foreach($q in $pts){ $pc.Add((New-Object System.Windows.Point -ArgumentList $q[0],$q[1])) }"
      "    $pl.Points=$pc"
      "    [void]$cv.Children.Add($pl)"
      "    if($big){ $al=9.0 } else { $al=5.0 }")
    (write-line s fh)))

(defun mlp:ps7 (fh)
  (foreach s
    '("    for($i=0;$i -lt $pts.Count-1;$i++){"
      "      $a=$pts[$i]; $b=$pts[$i+1]"
      "      $vx=$b[0]-$a[0]; $vy=$b[1]-$a[1]"
      "      $len=[Math]::Sqrt($vx*$vx+$vy*$vy)"
      "      if($len -lt 14){ continue }"
      "      $ux=$vx/$len; $uy=$vy/$len"
      "      $tx=$a[0]+$vx*0.62; $ty=$a[1]+$vy*0.62"
      "      $p1x=$tx+$ux*$al; $p1y=$ty+$uy*$al"
      "      $p2x=$tx-$ux*$al*0.4-$uy*$al*0.7; $p2y=$ty-$uy*$al*0.4+$ux*$al*0.7"
      "      $p3x=$tx-$ux*$al*0.4+$uy*$al*0.7; $p3y=$ty-$uy*$al*0.4-$ux*$al*0.7"
      "      $pg=New-Object System.Windows.Shapes.Polygon"
      "      $pg.Fill=(MpBr '#5C6BC0')"
      "      $pc2=New-Object System.Windows.Media.PointCollection"
      "      $pc2.Add((New-Object System.Windows.Point -ArgumentList $p1x,$p1y))"
      "      $pc2.Add((New-Object System.Windows.Point -ArgumentList $p2x,$p2y))"
      "      $pc2.Add((New-Object System.Windows.Point -ArgumentList $p3x,$p3y))"
      "      $pg.Points=$pc2"
      "      [void]$cv.Children.Add($pg)"
      "    }"
      "  }"
      "  if($big){ $rr=8.0 } else { $rr=4.0 }"
      "  $s0=$pts[0]"
      "  $e1=New-Object System.Windows.Shapes.Ellipse"
      "  $e1.Width=2*$rr; $e1.Height=2*$rr; $e1.Fill=(MpBr '#43A047')"
      "  [System.Windows.Controls.Canvas]::SetLeft($e1,$s0[0]-$rr)"
      "  [System.Windows.Controls.Canvas]::SetTop($e1,$s0[1]-$rr)"
      "  [void]$cv.Children.Add($e1)"
      "  if($pts.Count -gt 1){"
      "    $s1=$pts[$pts.Count-1]"
      "    $e2=New-Object System.Windows.Shapes.Ellipse"
      "    $e2.Width=2*$rr; $e2.Height=2*$rr; $e2.Fill=(MpBr '#E53935')"
      "    [System.Windows.Controls.Canvas]::SetLeft($e2,$s1[0]-$rr)"
      "    [System.Windows.Controls.Canvas]::SetTop($e2,$s1[1]-$rr)"
      "    [void]$cv.Children.Add($e2)"
      "  }"
      "  if($big -and $cw -gt 22){"
      "    $fs=[Math]::Max(9,[Math]::Min(20,$ch*0.3))"
      "    foreach($q in $global:cells){"
      "      $tb=New-Object System.Windows.Controls.TextBlock"
      "      $tb.Text=[string]$q[4]"
      "      $tb.FontSize=$fs"
      "      $tb.FontWeight=[System.Windows.FontWeights]::SemiBold"
      "      $tb.Foreground=(MpBr '#303F9F')"
      "      [System.Windows.Controls.Canvas]::SetLeft($tb,$q[0]+6)"
      "      [System.Windows.Controls.Canvas]::SetTop($tb,$q[1]+3)"
      "      [void]$cv.Children.Add($tb)"
      "    }"
      "  }"
      "}"
      "function global:MpSel {"
      "  $c=$global:ctl"
      "  $n=$global:nx*$global:ny"
      "  if($global:sel -lt 1){ $global:sel=1 }"
      "  if($global:sel -gt $n){ $global:sel=$n }"
      "  $ord=MpOrder $global:nx $global:ny ($global:pat % 4) ([int][Math]::Floor($global:pat/4)) $global:snk"
      "  $o=$ord[$global:sel-1]"
      "  $x1=$global:q1x+$o[0]*$global:dx"
      "  $y1=$global:q1y+$o[1]*$global:dy"
      "  $c.TxtSel.Text=('{0} / {1} 枚目' -f $global:sel,$n)"
      "  $c.TxtRange.Text=('範囲 ({0}, {1}) - ({2}, {3})' -f (MpFm $x1),(MpFm $y1),(MpFm ($x1+$global:fw)),(MpFm ($y1+$global:fh)))"
      "  $c.BtnPreview.Content=('{0}枚目をプレビュー' -f $global:sel)"
      "}"
      "function global:MpRefresh {"
      "  $c=$global:ctl"
      "  MpSel"
      "  MpDraw $c.Cv $c.Cv.ActualWidth $c.Cv.ActualHeight $global:nx $global:ny ($global:pat % 4) ([int][Math]::Floor($global:pat/4)) $global:snk $true $global:sel ($global:fw/$global:fh)"
      "  for($i=0;$i -lt 8;$i++){"
      "    $t=$global:thumbs[$i]"
      "    MpDraw $t[1] 84 56 3 3 ($i % 4) ([int][Math]::Floor($i/4)) $global:snk $false 0 1.4"
      "    if($i -eq $global:pat){")
    (write-line s fh)))

(defun mlp:ps8 (fh)
  (foreach s
    '("      $t[0].BorderBrush=(MpBr '#3F51B5'); $t[0].Background=(MpBr '#E8EAF6')"
      "    } else {"
      "      $t[0].BorderBrush=(MpBr '#E0E0E0'); $t[0].Background=(MpBr '#FFFFFF')"
      "    }"
      "  }"
      "}"
      "function global:MpModes {"
      "  $c=$global:ctl"
      "  $c.TbScl.IsEnabled=[bool]$c.Cus.IsChecked"
      "  $c.TbFld.IsEnabled=[bool]$c.ChkTof.IsChecked"
      "  $c.BtnBrowse.IsEnabled=[bool]$c.ChkTof.IsChecked"
      "  $c.TbBase.IsEnabled=[bool]$c.ChkTof.IsChecked"
      "  MpHint"
      "}"
      "function global:MpHint {"
      "  $c=$global:ctl"
      "  if($c.ChkTof.IsChecked -and $c.CbDev.SelectedIndex -ge 0){"
      "    $c.TxtHint.Text=('保存名の例: ' + $c.TbBase.Text + '_001' + (MpExt ([string]$global:devs[$c.CbDev.SelectedIndex])))"
      "  } else {"
      "    $c.TxtHint.Text='ファイルに出力しない場合は、そのまま印刷します'"
      "  }"
      "}"
      "function global:MpTof {"
      "  $c=$global:ctl"
      "  MpModes"
      "  if($c.ChkTof.IsChecked -and $c.CbDev.SelectedIndex -ge 0){"
      "    $cur=([string]$global:devs[$c.CbDev.SelectedIndex]).ToUpper()"
      "    if(-not ($cur.Contains('PDF') -or $cur.Contains('PNG') -or $cur.Contains('JPG') -or $cur.Contains('JPEG'))){"
      "      $idx=MpFindPdf"
      "      if($idx -ge 0){ $c.CbDev.SelectedIndex=$idx } else { MpErr 'PDF用のデバイスが見つかりません。プリンタ欄で選んでください' }"
      "    }"
      "  }"
      "}"
      "function global:MpSave([string]$act){"
      "  $c=$global:ctl"
      "  $t=[char]9"
      "  $L=New-Object System.Collections.ArrayList"
      "  [void]$L.Add('ACTION'+$t+$act)"
      "  $dev=''; if($c.CbDev.SelectedIndex -ge 0){ $dev=[string]$global:devs[$c.CbDev.SelectedIndex] }"
      "  $pap=''; if($c.CbPap.SelectedIndex -ge 0 -and $c.CbPap.SelectedIndex -lt $global:paps.Count){ $pap=[string]$global:paps[$c.CbPap.SelectedIndex][0] }"
      "  $ctb=''; if($c.CbCtb.SelectedIndex -gt 0){ $ctb=[string]$global:ctbs[$c.CbCtb.SelectedIndex] }"
      "  $ori=0; if($c.Ori1.IsChecked){ $ori=1 }; if($c.Ori2.IsChecked){ $ori=2 }"
      "  $fit='0'; if($c.Fit.IsChecked){ $fit='1' }"
      "  $ctr='0'; if($c.ChkCtr.IsChecked){ $ctr='1' }"
      "  $tof='0'; if($c.ChkTof.IsChecked){ $tof='1' }"
      "  $sk='0'; if($global:snk){ $sk='1' }"
      "  $w0=$global:win"
      "  if($global:maxd){ $bx=$global:rb[0]; $by=$global:rb[1]; $bw=$global:rb[2]; $bh=$global:rb[3] } else { $bx=$w0.Left; $by=$w0.Top; $bw=$w0.Width; $bh=$w0.Height }"
      "  [void]$L.Add('SELDEV'+$t+$dev)"
      "  [void]$L.Add('SELPAP'+$t+$pap)"
      "  [void]$L.Add('SELCTB'+$t+$ctb)"
      "  [void]$L.Add('ORI'+$t+$ori)"
      "  [void]$L.Add('FIT'+$t+$fit)"
      "  [void]$L.Add('SCL'+$t+$c.TbScl.Text.Trim())"
      "  [void]$L.Add('CTR'+$t+$ctr)"
      "  [void]$L.Add('TOF'+$t+$tof)"
      "  [void]$L.Add('FLD'+$t+$c.TbFld.Text.Trim())"
      "  [void]$L.Add('BASE'+$t+$c.TbBase.Text.Trim())"
      "  [void]$L.Add('PAT'+$t+$global:pat)"
      "  [void]$L.Add('SNK'+$t+$sk)"
      "  [void]$L.Add('PREV'+$t+$global:sel)"
      "  [void]$L.Add('UIW'+$t+(MpFm $bw))"
      "  [void]$L.Add('UIH'+$t+(MpFm $bh))"
      "  [void]$L.Add('UIX'+$t+(MpFm $bx))"
      "  [void]$L.Add('UIY'+$t+(MpFm $by))"
      "  [void]$L.Add('ZOOM'+$t+(MpFm $global:zoom))"
      "  [void]$L.Add('OPA'+$t+(MpFm $global:win.Opacity))"
      "  [System.IO.File]::WriteAllLines($Res,[string[]]$L.ToArray(),$global:enc)"
      "}"
      "function global:MpAct([string]$act){")
    (write-line s fh)))

(defun mlp:ps9 (fh)
  (foreach s
    '("  $c=$global:ctl"
      "  MpErr ''"
      "  if($act -ne 'refresh'){"
      "    if($c.CbPap.SelectedIndex -lt 0){ MpErr '用紙サイズを選択してください'; return }"
      "    if($c.Cus.IsChecked){"
      "      $t=0"
      "      $okp=[int]::TryParse($c.TbScl.Text.Trim(),[System.Globalization.NumberStyles]::None,$global:inv,[ref]$t)"
      "      if((-not $okp) -or $t -le 0){ MpErr '尺度の分母は1以上の整数で入力してください'; return }"
      "    }"
      "    if($c.ChkTof.IsChecked -and ($c.TbFld.Text.Trim() -eq '' -or $c.TbBase.Text.Trim() -eq '')){"
      "      MpErr '出力フォルダとファイル名を入力してください'; return"
      "    }"
      "  }"
      "  MpSave $act"
      "  $global:win.Close()"
      "}"
      "try{"
      "  $xml=[xml]$xaml"
      "  $global:win=[Windows.Markup.XamlReader]::Load((New-Object System.Xml.XmlNodeReader $xml))"
      "  $global:ctl=@{}"
      "  $nm=@('Header','Frame','Root','TxtSub','BtnMax','BtnClose','CbDev','CbPap','CbCtb','Ori0','Ori1',"
      "    'Ori2','Fit','Cus','TbScl','ChkCtr','ChkTof','TbFld','BtnBrowse','TbBase','TxtHint','PatGrid',"
      "    'ChkSnk','Cv','CvBorder','TxtInfo','BtnPrevSheet','BtnNextSheet','TxtSel','TxtRange','BtnPreview','TxtErr','BtnCancel',"
      "    'BtnOk')"
      "  foreach($n in $nm){"
      "    $global:ctl[$n]=$global:win.FindName($n)"
      "  }"
      "  $c=$global:ctl"
      "  $uw=MpD 'UIW' 0; $uh=MpD 'UIH' 0; $ux=MpD 'UIX' -99999; $uy=MpD 'UIY' -99999"
      "  if($uw -ge 860 -and $uh -ge 580){ $global:win.Width=$uw; $global:win.Height=$uh }"
      "  if($ux -gt -20000 -and $uy -gt -20000){"
      "    $global:win.WindowStartupLocation='Manual'"
      "    $global:win.Left=$ux"
      "    $global:win.Top=$uy"
      "  }"
      "  foreach($d in $global:devs){ [void]$c.CbDev.Items.Add($d) }"
      "  $i=[Array]::IndexOf($global:devs,(MpS 'SELDEV')); if($i -lt 0){ $i=0 }"
      "  if($global:devs.Count -gt 0){ $c.CbDev.SelectedIndex=$i }"
      "  foreach($p in $global:paps){ [void]$c.CbPap.Items.Add([string]$p[1]) }"
      "  $i=0"
      "  for($j=0;$j -lt $global:paps.Count;$j++){ if([string]$global:paps[$j][0] -eq (MpS 'SELPAP')){ $i=$j } }"
      "  if($global:paps.Count -gt 0){ $c.CbPap.SelectedIndex=$i }"
      "  foreach($d in $global:ctbs){ [void]$c.CbCtb.Items.Add($d) }"
      "  $i=[Array]::IndexOf($global:ctbs,(MpS 'SELCTB')); if($i -lt 0){ $i=0 }"
      "  if($global:ctbs.Count -gt 0){ $c.CbCtb.SelectedIndex=$i }"
      "  $c[('Ori'+(MpI 'ORI' 2))].IsChecked=$true"
      "  if((MpS 'FIT') -eq '1'){ $c.Fit.IsChecked=$true } else { $c.Cus.IsChecked=$true }"
      "  $c.TbScl.Text=(MpS 'SCL')"
      "  $c.ChkCtr.IsChecked=((MpS 'CTR') -eq '1')"
      "  $c.ChkTof.IsChecked=((MpS 'TOF') -eq '1')"
      "  $c.TbFld.Text=(MpS 'FLD')"
      "  $c.TbBase.Text=(MpS 'BASE')"
      "  $c.ChkSnk.IsChecked=$global:snk"
      "  $c.TxtSub.Text=('印刷範囲 {0} × {1}' -f (MpFm $global:fw),(MpFm $global:fh))"
      "  $c.TxtInfo.Text=('合計 {0} 枚 ({1}列 × {2}行)' -f ($global:nx*$global:ny),$global:nx,$global:ny)"
      "  $cn=@('左下','左上','右下','右上')"
      "  $dn=@('横','縦')"
      "  for($p=0;$p -lt 8;$p++){"
      "    $b=New-Object System.Windows.Controls.Border"
      "    $b.Margin=(New-Object System.Windows.Thickness -ArgumentList 4)"
      "    $b.Padding=(New-Object System.Windows.Thickness -ArgumentList 6)"
      "    $b.CornerRadius=(New-Object System.Windows.CornerRadius -ArgumentList 6)"
      "    $b.BorderThickness=(New-Object System.Windows.Thickness -ArgumentList 1.5)"
      "    $b.Cursor=[System.Windows.Input.Cursors]::Hand"
      "    $b.Background=(MpBr '#FFFFFF')"
      "    $b.Tag=$p"
      "    $sp=New-Object System.Windows.Controls.StackPanel"
      "    $cv2=New-Object System.Windows.Controls.Canvas"
      "    $cv2.Width=84"
      "    $cv2.Height=56")
    (write-line s fh)))

(defun mlp:ps10 (fh)
  (foreach s
    '("    $tb2=New-Object System.Windows.Controls.TextBlock"
      "    $tb2.Text=($cn[$p % 4]+'→'+$dn[[int][Math]::Floor($p/4)])"
      "    $tb2.FontSize=11"
      "    $tb2.HorizontalAlignment='Center'"
      "    $tb2.Margin=(New-Object System.Windows.Thickness -ArgumentList 0,4,0,0)"
      "    [void]$sp.Children.Add($cv2)"
      "    [void]$sp.Children.Add($tb2)"
      "    $b.Child=$sp"
      "    $b.Add_MouseLeftButtonUp({ param($s,$e) $global:pat=[int]$s.Tag; MpRefresh })"
      "    [void]$c.PatGrid.Children.Add($b)"
      "    $global:thumbs+=,@($b,$cv2)"
      "  }"
      "  $global:win.Opacity=[Math]::Max(0.55,[Math]::Min(1.0,$global:opa))"
      "  foreach($ch in $global:win.Content.Children){"
      "    if($ch -is [System.Windows.Shapes.Rectangle]){ $ch.Add_MouseLeftButtonDown({ param($s,$e) MpResize ([int]$s.Tag) }) }"
      "  }"
      "  $c.Header.Add_MouseLeftButtonDown({ param($s,$e) if($e.ClickCount -ge 2){ MpToggleMax } else { $global:win.DragMove() } })"
      "  if($global:zoom -ne 1){ $c.Root.LayoutTransform=(New-Object System.Windows.Media.ScaleTransform -ArgumentList $global:zoom,$global:zoom) }"
      "  MpModes"
      "  $c.ChkSnk.Add_Click({ $global:snk=[bool]$global:ctl.ChkSnk.IsChecked; MpRefresh })"
      "  $c.ChkTof.Add_Click({ MpTof })"
      "  $c.TbScl.MaxLength=6"
      "  $c.TbScl.Add_PreviewTextInput({ param($s,$e) if($e.Text -notmatch '^[0-9]+$'){ $e.Handled=$true } })"
      "  $c.Fit.Add_Click({ MpModes })"
      "  $c.Cus.Add_Click({ MpModes })"
      "  $c.TbBase.Add_TextChanged({ if($global:ready){ MpHint } })"
      "  $c.CbDev.Add_SelectionChanged({ if($global:ready){ MpAct 'refresh' } })"
      "  $c.BtnBrowse.Add_Click({"
      "    $d=New-Object System.Windows.Forms.FolderBrowserDialog"
      "    $d.SelectedPath=$global:ctl.TbFld.Text"
      "    if($d.ShowDialog() -eq 'OK'){ $global:ctl.TbFld.Text=$d.SelectedPath }"
      "  })"
      "  $c.BtnPrevSheet.Add_Click({ $global:sel=$global:sel-1; MpRefresh })"
      "  $c.BtnNextSheet.Add_Click({ $global:sel=$global:sel+1; MpRefresh })"
      "  $c.BtnPreview.Add_Click({ MpAct 'preview' })"
      "  $c.BtnOk.Add_Click({ MpAct 'ok' })"
      "  $c.BtnCancel.Add_Click({ $global:win.Close() })"
      "  $c.BtnClose.Add_Click({ $global:win.Close() })"
      "  $c.BtnMax.Add_Click({ MpToggleMax })"
      "  $global:win.Add_KeyDown({"
      "    param($s,$e)"
      "    if($e.Key -eq 'Escape'){ $global:win.Close() }"
      "    if($e.Key -eq 'F11'){ MpToggleMax }"
      "  })"
      "  $global:win.Add_PreviewMouseWheel({"
      "    param($s,$e)"
      "    if(([int][System.Windows.Input.Keyboard]::Modifiers -band 1) -ne 0){"
      "      if($e.Delta -gt 0){ $o=$global:win.Opacity+0.05 } else { $o=$global:win.Opacity-0.05 }"
      "      $global:win.Opacity=[Math]::Round([Math]::Max(0.55,[Math]::Min(1.0,$o)),2)"
      "      $e.Handled=$true"
      "    }"
      "    if(([int][System.Windows.Input.Keyboard]::Modifiers -band 2) -ne 0){"
      "      if($e.Delta -gt 0){ $z=$global:zoom+0.1 } else { $z=$global:zoom-0.1 }"
      "      $global:zoom=[Math]::Round([Math]::Max(0.7,[Math]::Min(2.0,$z)),1)"
      "      $global:ctl.Root.LayoutTransform=(New-Object System.Windows.Media.ScaleTransform -ArgumentList $global:zoom,$global:zoom)"
      "      $e.Handled=$true"
      "    }"
      "  })"
      "  $c.Cv.Add_SizeChanged({ if($global:ready){ MpRefresh } })"
      "  $c.Cv.Add_MouseLeftButtonDown({"
      "    param($s,$e)"
      "    $pt=$e.GetPosition($global:ctl.Cv)"
      "    $hit=0"
      "    foreach($q in $global:cells){"
      "      if($pt.X -ge $q[0] -and $pt.X -le ($q[0]+$q[2]) -and $pt.Y -ge $q[1] -and $pt.Y -le ($q[1]+$q[3])){ $hit=[int]$q[4]; break }"
      "    }"
      "    if($hit -gt 0){"
      "      $global:sel=$hit"
      "      MpRefresh"
      "      if($e.ClickCount -ge 2){ MpAct 'preview' }")
    (write-line s fh)))

(defun mlp:ps11 (fh)
  (foreach s
    '("    }"
      "  })"
      "  $global:win.Add_ContentRendered({"
      "    if(-not $global:ready){"
      "      $global:ready=$true"
      "      MpRefresh"
      "      $global:win.WindowState='Normal'"
      "      $global:win.Activate() | Out-Null"
      "    }"
      "  })"
      "  $global:win.WindowState='Normal'"
      "  $global:tick=0"
      "  $global:tm=New-Object System.Windows.Threading.DispatcherTimer"
      "  $global:tm.Interval=[TimeSpan]::FromMilliseconds(150)"
      "  $global:tm.Add_Tick({"
      "    param($s,$e)"
      "    $global:tick++"
      "    if($global:win.WindowState -eq 'Minimized'){ $global:win.WindowState='Normal' }"
      "    if($global:tick -le 3){"
      "      $global:win.Topmost=$true"
      "      [void]$global:win.Activate()"
      "      $global:win.Topmost=$false"
      "    }"
      "    if($global:tick -ge 8){ $s.Stop() }"
      "  })"
      "  $global:tm.Start()"
      "  [void]$global:win.ShowDialog()"
      "}catch{"
      "  [System.IO.File]::WriteAllLines($Res,[string[]]@('ERROR'+[char]9+$_.Exception.Message),$global:enc)"
      "}")
    (write-line s fh)))

(defun mlp:writePs (path / fh)
  (setq fh (open path "w"))
  (mlp:ps0 fh)
  (mlp:ps1 fh)
  (mlp:ps2 fh)
  (mlp:ps3 fh)
  (mlp:ps4 fh)
  (mlp:ps5 fh)
  (mlp:ps6 fh)
  (mlp:ps7 fh)
  (mlp:ps8 fh)
  (mlp:ps9 fh)
  (mlp:ps10 fh)
  (mlp:ps11 fh)
  (close fh)
  path)

;; ---------- 設定画面(PowerShell/WPF)との受け渡し ----------
(defun mlp:split (s ch / r p)
  (setq r '())
  (while (setq p (vl-string-search ch s))
    (setq r (cons (substr s 1 p) r)
          s (substr s (+ p 1 (strlen ch)))))
  (reverse (cons s r)))

(defun mlp:kv (fh k v) (write-line (strcat k (chr 9) v) fh))

(defun mlp:kget (k al d)
  (if (assoc k al) (cdr (assoc k al)) d))

(defun mlp:b2s (b) (if b "1" "0"))

;; PDF用デバイス名を探す(なければ nil)
(defun mlp:findPdf (devs / r)
  (foreach d devs
    (if (and (null r) (vl-string-search "DWG TO PDF" (strcase d))) (setq r d)))
  (foreach d devs
    (if (and (null r) (vl-string-search "PDF" (strcase d))) (setq r d)))
  r)

;; 指定デバイスの用紙一覧 ((正式名 . 表示名) ...)
(defun mlp:media (lay dev / r)
  (mlp:try 'vla-put-ConfigName (list lay dev))
  (mlp:try 'vla-RefreshPlotDeviceInfo (list lay))
  (setq r (mlp:try 'vla-GetCanonicalMediaNames (list lay)))
  (if r
      (mapcar '(lambda (c / x)
                 (cons c (if (setq x (mlp:try 'vla-GetLocaleMediaName (list lay c)))
                             (car x) c)))
              (mlp:lv (car r)))
      '()))

;; 設定画面の大きさ・位置・拡大率の保存/読込
(defun mlp:iniPath ()
  (if (getenv "APPDATA") (strcat (getenv "APPDATA") "\\MP_UI.ini") nil))

(defun mlp:loadUi ( / p f l kv)
  (setq p (mlp:iniPath))
  (if (and p (null *mlpUiW*) (findfile p))
      (progn
        (setq f (open p "r"))
        (while (setq l (read-line f))
          (setq kv (mlp:split l "="))
          (cond ((= (car kv) "W") (setq *mlpUiW* (atof (cadr kv))))
                ((= (car kv) "H") (setq *mlpUiH* (atof (cadr kv))))
                ((= (car kv) "X") (setq *mlpUiX* (atof (cadr kv))))
                ((= (car kv) "Y") (setq *mlpUiY* (atof (cadr kv))))
                ((= (car kv) "Z") (setq *mlpUiZ* (atof (cadr kv))))
                ((= (car kv) "O") (setq *mlpUiO* (atof (cadr kv))))))
        (close f))))

(defun mlp:saveUi ( / p f)
  (setq p (mlp:iniPath))
  (if (and p *mlpUiW*)
      (progn
        (setq f (open p "w"))
        (write-line (strcat "W=" (rtos *mlpUiW* 2 1)) f)
        (write-line (strcat "H=" (rtos *mlpUiH* 2 1)) f)
        (write-line (strcat "X=" (rtos *mlpUiX* 2 1)) f)
        (write-line (strcat "Y=" (rtos *mlpUiY* 2 1)) f)
        (write-line (strcat "Z=" (rtos (mlp:nz *mlpUiZ* 1.0) 2 1)) f)
        (write-line (strcat "O=" (rtos (mlp:nz *mlpUiO* 1.0) 2 2)) f)
        (close f))))

;; 結果を反映
(defun mlp:applyRes (al / v n)
  (setq *mlpDev* (mlp:kget "SELDEV" al *mlpDev*))
  (if (/= (mlp:kget "SELPAP" al "") "")
      (setq *mlpPap* (mlp:kget "SELPAP" al "")))
  (setq v (mlp:kget "SELCTB" al ""))
  (setq *mlpCtb* (if (= v "") nil v))
  (setq *mlpOri*  (atoi (mlp:kget "ORI" al "2"))
        *mlpFit*  (= (mlp:kget "FIT" al "0") "1")
        *mlpCtr*  (= (mlp:kget "CTR" al "1") "1")
        *mlpTof*  (= (mlp:kget "TOF" al "0") "1")
        *mlpFld*  (mlp:kget "FLD" al *mlpFld*)
        *mlpBase* (mlp:kget "BASE" al *mlpBase*)
        *mlpPat*  (atoi (mlp:kget "PAT" al "0"))
        *mlpSnk*  (= (mlp:kget "SNK" al "0") "1")
        *mlpPrv*  (max 1 (atoi (mlp:kget "PREV" al "1"))))
  (setq n (float (atoi (mlp:kget "SCL" al ""))))
  (if (> n 0) (setq *mlpScl* n))
  (setq *mlpUiW* (atof (mlp:kget "UIW" al "0"))
        *mlpUiH* (atof (mlp:kget "UIH" al "0"))
        *mlpUiX* (atof (mlp:kget "UIX" al "-99999"))
        *mlpUiY* (atof (mlp:kget "UIY" al "-99999"))
        *mlpUiZ* (atof (mlp:kget "ZOOM" al "1"))
        *mlpUiO* (atof (mlp:kget "OPA" al "1")))
  (mlp:saveUi))

;; 標準の用紙: ISOフルブリード A3 (420x297) → フルブリードA3 → A3 → 先頭
;; 正式名と表示名の両方を見て探す
(defun mlp:paperKey (m)
  (strcase (strcat (car m) " " (cdr m))))

(defun mlp:isFull (u)
  (if (or (vl-string-search "FULL" u)
          (vl-string-search "BLEED" u)
          (vl-string-search "フル" u))
      T nil))

(defun mlp:defPaper (media / r u)
  (foreach m media
    (setq u (mlp:paperKey m))
    (if (and (null r) (mlp:isFull u) (vl-string-search "A3" u)
             (vl-string-search "420" u))
        (setq r (car m))))
  (foreach m media
    (setq u (mlp:paperKey m))
    (if (and (null r) (mlp:isFull u) (vl-string-search "A3" u))
        (setq r (car m))))
  (foreach m media
    (setq u (mlp:paperKey m))
    (if (and (null r) (vl-string-search "A3" u))
        (setq r (car m))))
  (if r
      r
      (progn
        (if media
            (princ (strcat "\n[MP] フルブリードA3が見つからないため、先頭の用紙を選びます: "
                           (cdr (car media)))))
        (if media (car (car media)) nil))))

;; 設定画面を開く。戻り値: "ok" / "preview" / "refresh" / "cancel"
(defun mlp:ui (lay nx ny w h q1 dx dy
               / devs ctbs dev media cfg res ps1 fh sh cmd f l kv al act)
  (setq devs (mlp:lv (vla-GetPlotDeviceNames lay))
        ctbs (cons "(なし)" (mlp:lv (vla-GetPlotStyleTableNames lay))))
  (setq dev (cond ((and *mlpDev* (member *mlpDev* devs)) *mlpDev*)
                  ((mlp:findPdf devs))
                  (t (vla-get-ConfigName lay))))
  (setq *mlpDev* dev)
  (setq media (mlp:media lay dev))
  (if (not (assoc *mlpPap* media))
      (setq *mlpPap* (mlp:defPaper media)))
  (setq cfg (vl-filename-mktemp "mpcfg.txt")
        res (vl-filename-mktemp "mpres.txt")
        ps1 (vl-filename-mktemp "mpui.ps1"))
  (setq fh (open cfg "w"))
  (mlp:kv fh "FW"  (rtos w 2 6))
  (mlp:kv fh "FH"  (rtos h 2 6))
  (mlp:kv fh "Q1X" (rtos (car q1) 2 6))
  (mlp:kv fh "Q1Y" (rtos (cadr q1) 2 6))
  (mlp:kv fh "DX"  (rtos dx 2 6))
  (mlp:kv fh "DY"  (rtos dy 2 6))
  (mlp:kv fh "NX"  (itoa nx))
  (mlp:kv fh "NY"  (itoa ny))
  (mlp:kv fh "SELDEV" dev)
  (mlp:kv fh "SELPAP" (mlp:nz *mlpPap* ""))
  (mlp:kv fh "SELCTB" (mlp:nz *mlpCtb* ""))
  (mlp:kv fh "ORI" (itoa *mlpOri*))
  (mlp:kv fh "FIT" (mlp:b2s *mlpFit*))
  (mlp:kv fh "SCL" (itoa (fix (+ *mlpScl* 0.5))))
  (mlp:kv fh "CTR" (mlp:b2s *mlpCtr*))
  (mlp:kv fh "TOF" (mlp:b2s *mlpTof*))
  (mlp:kv fh "FLD" (mlp:nz *mlpFld* ""))
  (mlp:kv fh "BASE" (mlp:nz *mlpBase* ""))
  (mlp:kv fh "PAT" (itoa *mlpPat*))
  (mlp:kv fh "SNK" (mlp:b2s *mlpSnk*))
  (mlp:kv fh "PREV" (itoa *mlpPrv*))
  (mlp:kv fh "UIW" (rtos (mlp:nz *mlpUiW* 0.0) 2 1))
  (mlp:kv fh "UIH" (rtos (mlp:nz *mlpUiH* 0.0) 2 1))
  (mlp:kv fh "UIX" (rtos (mlp:nz *mlpUiX* -99999.0) 2 1))
  (mlp:kv fh "UIY" (rtos (mlp:nz *mlpUiY* -99999.0) 2 1))
  (mlp:kv fh "ZOOM" (rtos (mlp:nz *mlpUiZ* 1.0) 2 1))
  (mlp:kv fh "OPA" (rtos (mlp:nz *mlpUiO* 1.0) 2 2))
  (foreach d devs (mlp:kv fh "DEV" d))
  (foreach m media
    (write-line (strcat "PAP" (chr 9) (car m) (chr 9) (cdr m)) fh))
  (foreach c ctbs (mlp:kv fh "CTB" c))
  (close fh)
  (mlp:writePs ps1)
  (setq sh (vlax-create-object "WScript.Shell"))
  (setq cmd (strcat "powershell.exe -NoProfile -ExecutionPolicy Bypass -STA"
                    " -WindowStyle Hidden -File \"" ps1 "\" \"" cfg "\" \"" res "\""))
  (vl-catch-all-apply 'vlax-invoke (list sh 'Run cmd 0 :vlax-true))
  (vlax-release-object sh)
  (setq act "cancel" al '())
  (if (findfile res)
      (progn
        (setq f (open res "r"))
        (while (setq l (read-line f))
          (setq kv (mlp:split l (chr 9)))
          (if (cdr kv)
              (setq al (cons (cons (car kv) (cadr kv)) al))))
        (close f)
        (if (assoc "ERROR" al)
            (princ (strcat "\n設定画面のエラー: " (cdr (assoc "ERROR" al))))
            (progn
              (setq act (mlp:kget "ACTION" al "cancel"))
              (mlp:applyRes al)))))
  (foreach p (list cfg res ps1)
    (if (findfile p) (vl-file-delete p)))
  act)

;; ---------- 印刷設定の適用 / プレビュー / 一括印刷 ----------
(defun mlp:apply (lay w h)
  (mlp:try 'vla-put-ConfigName (list lay *mlpDev*))
  (mlp:try 'vla-RefreshPlotDeviceInfo (list lay))
  (mlp:try 'vla-put-PaperUnits (list lay 1))                ; mm
  (mlp:try 'vla-put-CanonicalMediaName (list lay *mlpPap*))
  (if *mlpCtb*
      (progn
        (mlp:try 'vla-put-StyleSheet (list lay *mlpCtb*))
        (mlp:try 'vla-put-PlotWithPlotStyles (list lay :vlax-true))))
  (mlp:try 'vla-put-PlotType (list lay 4))                  ; 窓
  (mlp:try 'vla-put-PlotRotation
           (list lay (cond ((= *mlpOri* 1) 1)
                           ((= *mlpOri* 2) 0)
                           ((> w h) 0)
                           (t 1))))
  (mlp:try 'vla-put-CenterPlot (list lay (if *mlpCtr* :vlax-true :vlax-false)))
  (if *mlpFit*
      (progn
        (mlp:try 'vla-put-UseStandardScale (list lay :vlax-true))
        (mlp:try 'vla-put-StandardScale (list lay 0)))
      (progn
        (mlp:try 'vla-put-UseStandardScale (list lay :vlax-false))
        (mlp:try 'vla-SetCustomScale (list lay 1.0 (float *mlpScl*))))))

(defun mlp:preview (doc lay fr w h / plt)
  (setq plt (vla-get-Plot doc))
  (mlp:apply lay w h)
  (princ "\n印刷プレビューを表示します。閉じると設定画面に戻ります。")
  (if (mlp:try 'vla-SetWindowToPlot
               (list lay (mlp:v2 (car fr)) (mlp:v2 (cadr fr))))
      (mlp:try 'vla-DisplayPlotPreview (list plt 1)))        ; 1=完全プレビュー
  (princ))

(defun mlp:run (doc lay frames w h / plt n i dev ext fld file bp r ok ng okf fr)
  (setq plt (vla-get-Plot doc)
        dev *mlpDev*
        n   (length frames)
        ok 0 ng 0)
  (if *mlpTof*
      (progn
        (setq fld *mlpFld*)
        (if (not (wcmatch fld "*\\")) (setq fld (strcat fld "\\")))
        (if (not (vl-file-directory-p fld)) (vl-mkdir fld))
        (setq ext (mlp:ext dev))))
  (setq bp (getvar "BACKGROUNDPLOT"))
  (setvar "BACKGROUNDPLOT" 0)
  (princ (strcat "\nデバイス: " dev
                 (if *mlpTof* (strcat " / 出力形式: " ext) " / 直接印刷")))
  (princ (strcat "\n印刷枚数: " (itoa n) " 枚 ("
                 (itoa *mlpNx*) " × " (itoa *mlpNy*) ")"))
  (setq i 0)
  (foreach fr frames
    (setq i (1+ i) okf nil)
    (princ (strcat "\n[" (itoa i) "/" (itoa n) "] 範囲 ("
                   (rtos (car (car fr)) 2 1) "," (rtos (cadr (car fr)) 2 1) ") - ("
                   (rtos (car (cadr fr)) 2 1) "," (rtos (cadr (cadr fr)) 2 1) ")"))
    ;; 毎枚、設定を再適用してから印刷範囲(窓)をセット
    (mlp:apply lay w h)
    (if (mlp:try 'vla-SetWindowToPlot
                 (list lay (mlp:v2 (car fr)) (mlp:v2 (cadr fr))))
        (if *mlpTof*
            (progn
              (setq file (strcat fld *mlpBase* "_" (mlp:pad i 3) ext))
              (if (findfile file) (vl-file-delete file))
              (setq r (mlp:try 'vla-PlotToFile (list plt file dev)))
              (cond
                ((and r (/= (car r) :vlax-false) (findfile file))
                 (setq okf T)
                 (princ (strcat "\n  → " file)))
                (r
                 (princ (strcat "\n  ※ 指定した名前のファイルができていません: " file)))))
            (progn
              (setq r (mlp:try 'vla-PlotToDevice (list plt dev)))
              (setq okf (and r (/= (car r) :vlax-false))))))
    (if okf (setq ok (1+ ok)) (setq ng (1+ ng))))
  (setvar "BACKGROUNDPLOT" bp)
  (princ (strcat "\n完了: 成功 " (itoa ok) " 枚 / 失敗 " (itoa ng) " 枚"))
  (if (and *mlpTof* (> ok 0))
      (princ (strcat "\n出力先: " fld))))

;; ---------- コマンド ----------
(defun c:MP ( / p1 p2 q1 q2 w h dx dy nx ny i j pt1 pt2 frames doc lay res k)
  ;; 初回のみ既定値を設定(以降は前回値を保持)
  (if (null *mlpInit*)
      (setq *mlpInit* T
            *mlpOri*  2          ; 用紙の向き: 横
            *mlpFit*  nil        ; 尺度: カスタム
            *mlpScl*  100.0      ; 1:100
            *mlpCtr*  T
            *mlpTof*  T          ; ファイルに出力(PDF)
            *mlpPat*  0
            *mlpPrv*  1
            *mlpSnk*  nil
            *mlpNx*   1
            *mlpNy*   1
            *mlpFld*  (getvar "DWGPREFIX")
            *mlpBase* (vl-filename-base (getvar "DWGNAME"))))
  (mlp:loadUi)

  ;; 印刷範囲: 前回値があれば Enter / P で再利用
  (initget "P")
  (setq p1 (getpoint
             (strcat "\n1枚目の印刷範囲 [1点目] を指定"
                     (if *mlpQ1* " [前回値(P)] <前回値>" "")
                     ": ")))
  (cond
    ((and *mlpQ1* (or (null p1) (= p1 "P")))
     (setq q1 *mlpQ1* q2 *mlpQ2*)
     (princ "\n前回の印刷範囲を使用します。"))
    ((and p1 (listp p1))
     (setq p2 (getcorner p1 "\n1枚目の印刷範囲 [2点目] を指定: "))
     (if p2
         (setq q1 (list (min (car p1) (car p2)) (min (cadr p1) (cadr p2)))
               q2 (list (max (car p1) (car p2)) (max (cadr p1) (cadr p2)))))))

  (if (and q1 q2)
      (progn
        (setq w (- (car q2) (car q1))
              h (- (cadr q2) (cadr q1)))
        (if (or (< w 1e-6) (< h 1e-6))
            (princ "\n印刷範囲の幅または高さが 0 です。")
            (progn
              (setq *mlpQ1* q1 *mlpQ2* q2)       ; 範囲を記憶
              ;; ピッチ・枚数(前回値を既定に)
              (setq dx (getdist q1 (strcat "\n横方向(X)のピッチ <"
                                           (rtos (mlp:nz *mlpDx* w) 2 1) ">: ")))
              (setq dy (getdist q1 (strcat "\n縦方向(Y)のピッチ <"
                                           (rtos (mlp:nz *mlpDy* h) 2 1) ">: ")))
              (if (null dx) (setq dx (mlp:nz *mlpDx* w)))
              (if (null dy) (setq dy (mlp:nz *mlpDy* h)))
              (setq nx (getint (strcat "\n横方向(X)の枚数 <"
                                       (itoa (mlp:nz *mlpNx* 1)) ">: ")))
              (setq ny (getint (strcat "\n縦方向(Y)の枚数 <"
                                       (itoa (mlp:nz *mlpNy* 1)) ">: ")))
              (if (null nx) (setq nx (mlp:nz *mlpNx* 1)))
              (if (null ny) (setq ny (mlp:nz *mlpNy* 1)))
              (if (< nx 1) (setq nx 1))
              (if (< ny 1) (setq ny 1))
              (setq *mlpDx* dx *mlpDy* dy *mlpNx* nx *mlpNy* ny)   ; 記憶
              (if (> *mlpPrv* (* nx ny)) (setq *mlpPrv* 1))

              ;; 全枠を図面上に仮表示
              (setq j 0)
              (repeat ny
                (setq i 0)
                (repeat nx
                  (setq pt1 (list (+ (car q1) (* i dx)) (+ (cadr q1) (* j dy)))
                        pt2 (list (+ (car pt1) w) (+ (cadr pt1) h)))
                  (grdraw pt1 (list (car pt2) (cadr pt1)) 1)
                  (grdraw (list (car pt2) (cadr pt1)) pt2 1)
                  (grdraw pt2 (list (car pt1) (cadr pt2)) 1)
                  (grdraw (list (car pt1) (cadr pt2)) pt1 1)
                  (setq i (1+ i)))
                (setq j (1+ j)))

              (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
              (setq lay (vla-get-ActiveLayout doc))

              ;; 設定画面(プレビュー/デバイス変更の間は繰り返す)
              (setq res (mlp:ui lay nx ny w h q1 dx dy))
              (while (member res '("preview" "refresh"))
                (if (= res "preview")
                    (progn
                      (setq frames (mlp:mkframes q1 dx dy w h nx ny))
                      (setq k (max 1 (min *mlpPrv* (length frames))))
                      (mlp:preview doc lay (nth (1- k) frames) w h)))
                (setq res (mlp:ui lay nx ny w h q1 dx dy)))

              (if (= res "ok")
                  (progn
                    (setq frames (mlp:mkframes q1 dx dy w h nx ny))
                    (mlp:run doc lay frames w h))
                  (princ "\nキャンセルしました。"))
              (redraw)))))
  (princ))

(princ "\n複数印刷 読込完了: MP で実行")
(princ)