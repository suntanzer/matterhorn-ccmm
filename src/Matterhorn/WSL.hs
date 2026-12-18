-- | Windows clipboard and path helpers for running inside WSL, where the
-- X11/Wayland clipboard tools are absent and the user's files, copied
-- files and screenshots live on the Windows side.
module Matterhorn.WSL
  ( isWSL
  , wslCopyText
  , wslClipboardFiles
  , toLinuxPath
  , looksLikeWindowsPath
  , unquotePath
  , macClipboardFiles
  , waylandSession
  , waylandCopyText
  , waylandClipboardFiles
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import qualified Control.Exception as E
import qualified Data.ByteString as BS
import           Data.Bits ( shiftL, shiftR, (.&.), (.|.) )
import qualified Data.Char as C
import           Data.List ( isInfixOf, stripPrefix )
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as T
import           Data.Time ( defaultTimeLocale, formatTime, getZonedTime )
import           System.Directory ( findExecutable, getTemporaryDirectory )
import           System.Environment ( lookupEnv )
import           System.Exit ( ExitCode(..) )
import           System.FilePath ( (</>) )
import           System.IO ( IOMode(..), hClose, hSetBinaryMode, withBinaryFile, withFile )
import           System.Process ( CreateProcess(..), StdStream(..), createProcess
                                , proc, readProcessWithExitCode, waitForProcess )


clipExe, powershellExe :: FilePath
clipExe = "/mnt/c/Windows/System32/clip.exe"
powershellExe = "/mnt/c/Windows/System32/WindowsPowerShell/v1.0/powershell.exe"

-- | True when running under WSL (the kernel release names Microsoft).
isWSL :: IO Bool
isWSL = do
    r <- E.try (readFile "/proc/sys/kernel/osrelease") :: IO (Either E.SomeException String)
    return $ either (const False) (("microsoft" `isInfixOf`) . map C.toLower) r

-- | Put text on the Windows clipboard. clip.exe reads UTF-16LE (with a
-- byte order mark) correctly, so Chinese text survives.
wslCopyText :: Text -> IO (Either Text ())
wslCopyText t = do
    r <- E.try $ do
        (Just hIn, _, _, ph) <- createProcess (proc clipExe []) { std_in = CreatePipe }
        hSetBinaryMode hIn True
        BS.hPut hIn $ BS.pack [0xFF, 0xFE] <> T.encodeUtf16LE t
        hClose hIn
        waitForProcess ph
    return $ case r of
        Left (e :: E.SomeException) -> Left $ "clip.exe failed: " <> T.pack (show e)
        Right ExitSuccess -> Right ()
        Right (ExitFailure n) -> Left $ "clip.exe exited with " <> T.pack (show n)

-- | The files on the Windows clipboard, as WSL paths: files copied in
-- Explorer, or a copied image/screenshot saved as a PNG in %TEMP%.
wslClipboardFiles :: IO (Either Text [FilePath])
wslClipboardFiles = do
    let encoded = base64 $ T.encodeUtf16LE clipboardScript
        args = ["-NoProfile", "-NonInteractive", "-STA", "-EncodedCommand", encoded]
    -- Read stdout as bytes: PowerShell writes UTF-8 paths there, while its
    -- stderr (progress records, localized GBK errors) is discarded.
    r <- E.try $ withFile "/dev/null" ReadWriteMode $ \devNull -> do
        (_, Just hOut, _, ph) <- createProcess (proc powershellExe args)
            { std_in = UseHandle devNull, std_out = CreatePipe, std_err = UseHandle devNull }
        hSetBinaryMode hOut True
        out <- BS.hGetContents hOut
        code <- waitForProcess ph
        return (code, T.decodeUtf8With T.lenientDecode out)
    case r of
        Left (e :: E.SomeException) -> return $ Left $ "powershell.exe failed: " <> T.pack (show e)
        Right (ExitFailure n, _) -> return $ Left $ "powershell.exe exited with " <> T.pack (show n)
        Right (ExitSuccess, out) -> do
            let winPaths = filter (not . T.null) $ T.strip <$> T.lines out
            converted <- mapM toLinuxPath winPaths
            return $ Right $ T.unpack <$> converted

clipboardScript :: Text
clipboardScript = T.unlines
    [ "$ErrorActionPreference = 'Stop'"
    , "$ProgressPreference = 'SilentlyContinue'"
    , "Add-Type -AssemblyName System.Windows.Forms, System.Drawing"
    , "[Console]::OutputEncoding = [Text.Encoding]::UTF8"
    , "$c = [Windows.Forms.Clipboard]"
    -- Another program may hold the clipboard open for a moment; retry.
    , "for ($i = 0; $i -lt 10; $i++) {"
    , "  try {"
    , "    if ($c::ContainsFileDropList()) { foreach ($f in $c::GetFileDropList()) { if (Test-Path -LiteralPath $f -PathType Leaf) { [Console]::Out.WriteLine($f) } } }"
    , "    elseif ($c::ContainsImage()) {"
    , "      $p = Join-Path $env:TEMP ('screenshot-' + (Get-Date -Format 'yyyyMMdd-HHmmss') + '.png')"
    , "      $c::GetImage().Save($p, [Drawing.Imaging.ImageFormat]::Png)"
    , "      [Console]::Out.WriteLine($p)"
    , "    }"
    , "    exit 0"
    , "  } catch [Runtime.InteropServices.ExternalException] { Start-Sleep -Milliseconds 150 }"
    , "}"
    , "exit 1"
    ]

-- | Drop one pair of surrounding quotes (Windows Terminal adds them when
-- a dragged-in path contains spaces).
unquotePath :: Text -> Text
unquotePath p0 =
    let p = T.strip p0
    in case (T.uncons p, T.unsnoc p) of
        (Just (a, _), Just (_, b)) | T.length p >= 2, a == b, a `elem` ['"', '\''] -> T.init (T.tail p)
        _ -> p

-- | @C:\\...@, @C:/...@ or a UNC path.
looksLikeWindowsPath :: Text -> Bool
looksLikeWindowsPath p = case T.unpack p of
    (d:':':s:_) | C.isAsciiUpper (C.toUpper d), s `elem` ['\\', '/'] -> True
    ('\\':'\\':_) -> True
    _ -> False

-- | Convert a Windows path to its WSL form with @wslpath -u@; other
-- paths are returned unchanged.
toLinuxPath :: Text -> IO Text
toLinuxPath p
    | not (looksLikeWindowsPath p) = return p
    | otherwise = do
        r <- E.try $ readProcessWithExitCode "wslpath" ["-u", T.unpack p] ""
        return $ case r of
            Right (ExitSuccess, out, _) | not (null out) -> T.strip $ T.pack out
            Right _ -> p
            Left (_ :: E.SomeException) -> p

-- | Standard base64 (for PowerShell's -EncodedCommand).
base64 :: BS.ByteString -> String
base64 = go . BS.unpack
    where
        alphabet = ['A'..'Z'] <> ['a'..'z'] <> ['0'..'9'] <> "+/"
        enc :: Int -> Char
        enc i = alphabet !! (i .&. 63)
        go (a:b:c:rest) =
            let n = (fromIntegral a `shiftL` 16) .|. (fromIntegral b `shiftL` 8) .|. fromIntegral c
            in enc (n `shiftR` 18) : enc (n `shiftR` 12) : enc (n `shiftR` 6) : enc n : go rest
        go [a, b] =
            let n = (fromIntegral a `shiftL` 16) .|. (fromIntegral b `shiftL` 8)
            in [enc (n `shiftR` 18), enc (n `shiftR` 12), enc (n `shiftR` 6), '=']
        go [a] =
            let n = fromIntegral a `shiftL` 16
            in [enc (n `shiftR` 18), enc (n `shiftR` 12), '=', '=']
        go [] = []

-- | macOS: the clipboard's image (saved as a PNG in the temp folder) or
-- the file copied in Finder, read with AppleScript.
macClipboardFiles :: IO (Either Text [FilePath])
macClipboardFiles = do
    r <- E.try $ readProcessWithExitCode "/usr/bin/osascript" ["-e", T.unpack macClipboardScript] ""
    return $ case r of
        Left (e :: E.SomeException) -> Left $ "osascript failed: " <> T.pack (show e)
        Right (ExitSuccess, out, _) ->
            Right $ filter (not . null) $ map (T.unpack . T.strip) $ T.lines $ T.pack out
        Right (ExitFailure _, _, err) -> Left $ T.strip $ T.pack err

macClipboardScript :: Text
macClipboardScript = T.unlines
    [ "set p to (POSIX path of (path to temporary items)) & \"screenshot-\" & (do shell script \"date +%Y%m%d-%H%M%S\") & \".png\""
    , "try"
    , "  set img to the clipboard as «class PNGf»"
    , "  set fh to open for access (POSIX file p) with write permission"
    , "  set eof fh to 0"
    , "  write img to fh"
    , "  close access fh"
    , "  return p"
    , "on error"
    , "  try"
    , "    return POSIX path of (the clipboard as «class furl»)"
    , "  on error"
    , "    return \"\""
    , "  end try"
    , "end try"
    ]

-- | A Wayland desktop session with wl-clipboard installed (e.g. Fedora
-- GNOME), where the X11 tools that Hclip uses are not available.
waylandSession :: IO Bool
waylandSession = do
    display <- lookupEnv "WAYLAND_DISPLAY"
    tool <- findExecutable "wl-copy"
    return $ maybe False (not . null) display && isJust tool

-- | Put text on the Wayland clipboard with wl-copy.
waylandCopyText :: Text -> IO (Either Text ())
waylandCopyText t = do
    r <- E.try $ do
        (Just hIn, _, _, ph) <- createProcess (proc "wl-copy" []) { std_in = CreatePipe }
        hSetBinaryMode hIn True
        BS.hPut hIn $ T.encodeUtf8 t
        hClose hIn
        waitForProcess ph
    return $ case r of
        Left (e :: E.SomeException) -> Left $ "wl-copy failed: " <> T.pack (show e)
        Right ExitSuccess -> Right ()
        Right (ExitFailure n) -> Left $ "wl-copy exited with " <> T.pack (show n)

-- | Files copied in the file manager (text/uri-list), or a copied image
-- / screenshot saved as a PNG in the temp folder, via wl-paste.
waylandClipboardFiles :: IO (Either Text [FilePath])
waylandClipboardFiles = do
    types <- E.try $ readProcessWithExitCode "wl-paste" ["--list-types"] ""
    case types of
        Left (e :: E.SomeException) -> return $ Left $ "wl-paste failed: " <> T.pack (show e)
        Right (ExitFailure _, _, _) -> return $ Right []
        Right (ExitSuccess, out, _)
            | "text/uri-list" `elem` lines out -> do
                r <- E.try $ readProcessWithExitCode "wl-paste" ["--no-newline", "--type", "text/uri-list"] ""
                return $ case r of
                    Right (ExitSuccess, uris, _) ->
                        Right [ percentDecode p | l <- lines uris
                              , Just p <- [stripPrefix "file://" (filter (/= '\r') l)] ]
                    Left (e :: E.SomeException) -> Left $ "wl-paste failed: " <> T.pack (show e)
                    Right (ExitFailure _, _, err) -> Left $ T.strip $ T.pack err
            | "image/png" `elem` lines out -> do
                tmp <- getTemporaryDirectory
                stamp <- formatTime defaultTimeLocale "%Y%m%d-%H%M%S" <$> getZonedTime
                let path = tmp </> ("screenshot-" <> stamp <> ".png")
                r <- E.try $ withBinaryFile path WriteMode $ \h -> do
                    (_, _, _, ph) <- createProcess (proc "wl-paste" ["--type", "image/png"]) { std_out = UseHandle h }
                    waitForProcess ph
                return $ case r of
                    Right ExitSuccess -> Right [path]
                    Right (ExitFailure n) -> Left $ "wl-paste exited with " <> T.pack (show n)
                    Left (e :: E.SomeException) -> Left $ "wl-paste failed: " <> T.pack (show e)
            | otherwise -> return $ Right []

-- | Decode %XX escapes in a file:// URI path (UTF-8).
percentDecode :: String -> FilePath
percentDecode = T.unpack . T.decodeUtf8With T.lenientDecode . BS.pack . go
    where
        go ('%':a:b:rest) | C.isHexDigit a, C.isHexDigit b =
            fromIntegral (C.digitToInt a * 16 + C.digitToInt b) : go rest
        go (c:rest) = map fromIntegral (BS.unpack (T.encodeUtf8 (T.singleton c))) <> go rest
        go [] = []
