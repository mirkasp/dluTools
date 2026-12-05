unit dluSQLiteInfo;

{$mode ObjFPC}{$H+}
{$modeswitch UNICODESTRINGS+}

interface

{ TuSQLiteInfo }
type TuSQLiteInfo = class
   strict private
      FRequestedEngineFile : UnicodeString;   // Ścieżka/nazwa przekazana przez użytkownika
      FResolvedEngineFile  : UnicodeString;   // Znaleziona ścieżka biblioteki
      FEngineFileVersion   : UnicodeString;   // Wersja biblioteki
      FEngineFileBitness   : UnicodeString;   // Architektura biblioteki
      //
      FSQLiteDbFile        : UnicodeString;
      //
      function GetEngineInfo: UnicodeString;
      function ResolveEngineFile: UnicodeString;
      procedure ReadEngineMetadata;
      procedure Setup(const ASQLiteFileName: UnicodeString);
   public
      const SQLiteEngineDefaultFileName = 'sqlite3.dll';
      //
      constructor Create(const ASQLiteFileName: AnsiString); overload;
      constructor Create(const ASQLiteFileName: UnicodeString); overload;
      constructor Create; overload;

      property SQLiteEngineRequestedFile : UnicodeString read FRequestedEngineFile;
      property SQLiteEngineFile    : UnicodeString read FResolvedEngineFile;
      property SQLiteEngineVersion : UnicodeString read FEngineFileVersion;
      property SQLiteEngineBitness : UnicodeString read FEngineFileBitness;
      property SQLiteEngineInfo    : UnicodeString read GetEngineInfo;
      property SQLiteDbFile        : UnicodeString read FSQLiteDbFile write FSQLiteDbFile;
end;

function GetSQLiteEngineInfo(const ASQLiteFileName: AnsiString): AnsiString; overload;
function GetSQLiteEngineInfo(const ASQLiteFileName: UnicodeString): UnicodeString; overload;
function GetSQLiteEngineInfo(): AnsiString; overload;

implementation

uses SysUtils
   , dluFileInfo
   , dluFileLocator
   ;

function GetSQLiteEngineInfo(const ASQLiteFileName: UnicodeString): UnicodeString;
   var SQLiteInfo: TuSQLiteInfo;
begin
   SQLiteInfo := TuSQLiteInfo.Create(ASQLiteFileName);
   try
      Result := SQLiteInfo.SQLiteEngineInfo;
   finally
      SQLiteInfo.Free;
   end;
end;

function GetSQLiteEngineInfo(const ASQLiteFileName: AnsiString): AnsiString;
begin
   // Rzutowania respektują tag strony kodowej (w przeciwieństwie do UTF8Decode/UTF8Encode)
   Result := AnsiString(GetSQLiteEngineInfo(UnicodeString(ASQLiteFileName)));
end;

function GetSQLiteEngineInfo(): AnsiString;
begin
   Result := AnsiString(GetSQLiteEngineInfo(UnicodeString('')));
end;

{ TuSQLiteInfo }

constructor TuSQLiteInfo.Create(const ASQLiteFileName: AnsiString);
begin
   inherited Create;
   Setup(UnicodeString(ASQLiteFileName));
end;

constructor TuSQLiteInfo.Create(const ASQLiteFileName: UnicodeString);
begin
   inherited Create;
   Setup(ASQLiteFileName);
end;

constructor TuSQLiteInfo.Create;
begin
   inherited Create;
   Setup('');
end;

procedure TuSQLiteInfo.Setup(const ASQLiteFileName: UnicodeString);
begin
   FRequestedEngineFile := ASQLiteFileName;
   FEngineFileVersion       := '';
   FEngineFileBitness       := '';
   FSQLiteDbFile        := '';

   FResolvedEngineFile  := ResolveEngineFile;
   ReadEngineMetadata;
end;

function TuSQLiteInfo.ResolveEngineFile: UnicodeString;
   var Name, Candidate: UnicodeString;
begin
   Result := '';

   if FRequestedEngineFile <> '' then begin
      // Podano ścieżkę z katalogiem: sprawdzamy tylko ją, bez podstawiania innej biblioteki
      if ExtractFilePath(FRequestedEngineFile) <> '' then begin
         Candidate := ExpandFileName(FRequestedEngineFile);
         if FileExists(Candidate) then Result := Candidate;
         Exit;
      end;
      Name := FRequestedEngineFile;   // sama nazwa pliku
   end else begin
      Name := SQLiteEngineDefaultFileName;
   end;

   // 1. Katalog aplikacji (ExtractFilePath zwraca już końcowy separator)
   Candidate := ExtractFilePath(ParamStr(0)) + Name;
   if FileExists(Candidate) then Exit(Candidate);

   // 2. dluFileLocator (String tam == AnsiString), jawne konwersje
   Result := UnicodeString(LookForFile(AnsiString(Name), true, []));
end;

procedure TuSQLiteInfo.ReadEngineMetadata;
   var PEType: TPEType;
begin
   if FResolvedEngineFile = '' then Exit;

   FEngineFileVersion := GetFileVersion(FResolvedEngineFile);

   PEType := GetPEType(FResolvedEngineFile);
   if PEType <> pe_unknown then FEngineFileBitness := cPEType[PEType];
end;

function TuSQLiteInfo.GetEngineInfo: UnicodeString;
begin
   if FEngineFileVersion = '' then Exit('');

   Result := FEngineFileVersion;
   if FEngineFileBitness <> '' then
      Result := Result + ' (' + FEngineFileBitness + ')';
end;

end.
