module Core.Run where

import Core.Act
import Core
import Core.Gate
import Core.Walk

data Output
  = OutSchema
  | OutPermission Bool
  | OutApps [AppInfo]
  | OutTree Path [Node] Bool
  | OutFound [Node] Bool
  | OutDone (Maybe Address)
  | OutInput Address ClipboardOutcome

runCommand :: Desktop h -> Command -> Blind Output
runCommand d = \case
  Schema -> pure OutSchema
  RequestPermission -> OutPermission <$> dPromptPermission d
  Apps -> OutApps <$> dListApps d
  Guarded command -> do
    granted <- dHasPermission d
    ensure granted (Failure PermissionDenied "Accessibility permission is required" "blindly4 request-permission")
    runAppCommand d command

runAppCommand :: Desktop h -> AppCommand -> Blind Output
runAppCommand d = \case
  Activate pid -> done (activate d pid)
  Tree target path limits -> fromRoot d target path (tree d limits)
  Find target query -> fromRoot d target (qUnder query) (find d query)
  Press addr guards -> doneAt addr (press d addr guards)
  Focus addr -> element addr ESetFocus
  ShowMenu addr -> element addr (EPerform ActShowMenu)
  ScrollTo addr -> element addr (EPerform ActScrollTo)
  Input addr value -> OutInput addr <$> input d addr value
  Type pid value -> done (activate d pid *> mapM_ (applyKey d (AtApp pid) . IType) (typedChunks value))
  Key pid chord draft -> done (key d pid chord draft)
  Click pid point -> done (activate d pid *> applyPointer d pid (IClick point))
  Hover addr -> doneAt addr (atPoint d addr IHover)
  Scroll addr direction amount -> doneAt addr (atPoint d addr (\point -> IScroll point direction amount))
  where
    done action = OutDone Nothing <$ action
    doneAt addr action = OutDone (Just addr) <$ action
    element addr effect = doneAt addr (resolve d addr >>= \node -> applyElement d addr node effect)

fromRoot :: Desktop h -> Target -> Maybe Path -> (Path -> h -> Blind Output) -> Blind Output
fromRoot d target path commandAtRoot = do
  pid <- resolveTarget d target
  let start = maybe rootPath id path
  resolve d (Address pid start) >>= commandAtRoot start

tree :: Desktop h -> Limits -> Path -> h -> Blind Output
tree d (Limits depth nodes) path root =
  uncurry (OutTree path) <$> scan d budget (countInt depth) (const True) budget path root
  where budget = countInt nodes

find :: Desktop h -> Query -> Path -> h -> Blind Output
find d query path root = do
  let limit = countInt (qLimit query)
  (nodes, cut) <- scan d nodeBudgetMax (countInt (qDepth query)) (matchesQuery query) (limit + 1) path root
  pure (OutFound (take limit nodes) (cut || length nodes > limit))

atPoint :: Desktop h -> Address -> (Point -> PointerEffect) -> Blind ()
atPoint d addr effect = do
  point <- resolve d addr >>= dProps d >>= frameCenter addr
  let pid = addrPid addr
  activate d pid *> applyPointer d pid (effect point)
