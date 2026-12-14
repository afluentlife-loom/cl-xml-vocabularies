// The app around a generated form (internal record of 2026-10-26 C3): one activity showing the
// view compose.xsl wrote, its store fed by a selvedge-remote server (the
// emulator reaches the host's as ws://10.0.2.2:7360/, the default; an intent
// extra "url" names another). The form's view and the name it is served
// under are written into Form.kt by xforms/tools/compose-project.lisp.
package xforms.app

import android.os.Bundle
import androidx.activity.ComponentActivity
import androidx.activity.compose.setContent
import androidx.compose.material3.MaterialTheme
import xforms.generated.FormStore
import xforms.generated.RemoteSession

class MainActivity : ComponentActivity() {
    private val store = FormStore(REMOTE_NAME)

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        RemoteSession(store, url = intent.getStringExtra("url") ?: "ws://10.0.2.2:7360/").start()
        setContent { MaterialTheme { Form(store) } }
    }
}
