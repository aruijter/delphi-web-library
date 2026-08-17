unit DiscoAgent.Types;

interface

uses
  System.Generics.Collections;

type
  TRelease = record
    Id: integer;
    PackageName: string;
    Version: string;
    ReleaseMoment: TDateTime;
    Kind: byte;
    FileExtension: string;
  end;

  TReleases = class(TList<TRelease>)
  end;

implementation

end.
