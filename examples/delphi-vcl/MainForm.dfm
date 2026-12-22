object FormMain: TFormMain
  Left = 0
  Top = 0
  Caption = 'dynamic-json-converter - VCL example (Delphi only)'
  ClientHeight = 420
  ClientWidth = 640
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  OnCreate = FormCreate
  TextHeight = 15
  object MemoJson: TMemo
    Left = 8
    Top = 8
    Width = 624
    Height = 150
    Anchors = [akLeft, akTop, akRight]
    Lines.Strings = (
      '{"Name":"Main Store","Products":[]}')
    TabOrder = 0
  end
  object ButtonConvert: TButton
    Left = 8
    Top = 166
    Width = 160
    Height = 28
    Caption = 'Convert JSON -> object -> JSON'
    TabOrder = 1
    OnClick = ButtonConvertClick
  end
  object MemoResult: TMemo
    Left = 8
    Top = 202
    Width = 624
    Height = 210
    Anchors = [akLeft, akTop, akRight, akBottom]
    ReadOnly = True
    TabOrder = 2
  end
end
