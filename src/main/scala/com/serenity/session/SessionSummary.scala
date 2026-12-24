package com.serenity.session

import java.nio.file.Path

final case class SessionSummary(
    recentFiles: List[Path],
    recentFolders: List[Path],
    resumeIdentifier: String,
    unsavedCount: Int
)
