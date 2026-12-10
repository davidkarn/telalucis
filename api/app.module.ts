import { Module } from '@nestjs/common';
import { PassportModule } from '@nestjs/passport';
import { AdminController } from './admin.controller';
import { AdminGuard } from './admin.guard';
import { AdminService } from './admin.service';
import { AuthController } from './auth.controller';
import { AuthorsController } from './authors.controller';
import { AuthorsService } from './authors.service';
import { ChatsController } from './chats.controller.ts';
import { ChatsService } from './chats.service.ts';
import { BooksController } from './books.controller';
import { CategoriesController } from './categories.controller.ts';
import { ContactController } from './contact.controller.ts';
import { BookSuggestionsController } from './book_suggestions.controller.ts';
import { BooksService } from './books.service';
import { CitationSourcePagesController, CitationsController } from './citations.controller';
import { CitationsService } from './citations.service';
import { DatabaseModule } from './database.module';
import { EbooksController } from './ebooks.controller';
import { EbooksService } from './ebooks.service';
import { GoogleStrategy } from './google.strategy';
import { JournalsController } from './journals.controller';
import { NoteFoldersController, NotesController } from './notes.controller.ts';
import { ApiTokensController } from './api_tokens.controller.ts';
import { LatinController } from './latin.controller';
import { LatinService } from './latin.service';
import { KindleImportService } from './kindle_import.service.ts';
import { EvernoteImportService } from './evernote_import.service.ts';
import { NoteAssetsService } from './note_assets.service.ts';
import { JournalsService } from './journals.service';
import { PageViewsController, PageViewsService } from './page_views.controller.ts';
import { SearchController } from './search.controller';
import { SeoController } from './seo.controller';
import { SeoService } from './seo.service';
import { SessionSerializer } from './session.serializer';
import { googleAuthConfig } from '../core/user_auth';

@Module({
  imports:     [DatabaseModule, PassportModule.register({ session: true })],
  controllers: [
    CategoriesController,
    ContactController,
    BookSuggestionsController,
    AdminController, AuthController, AuthorsController, BooksController, ChatsController, CitationsController, CitationSourcePagesController,
    EbooksController, JournalsController, LatinController, NoteFoldersController, NotesController,
    ApiTokensController,
    PageViewsController, SearchController, SeoController,
  ],
  providers:   [
    AdminGuard, AdminService, AuthorsService, BooksService, ChatsService, CitationsService, EbooksService,
    EvernoteImportService, JournalsService, KindleImportService, LatinService, NoteAssetsService, PageViewsService, SeoService, SessionSerializer,
    // signing in with Google, when GOOGLE_CLIENT_ID and GOOGLE_CLIENT_SECRET are set
    ...(googleAuthConfig(process.env) === undefined ? [] : [GoogleStrategy]),
  ],
})
export class AppModule {}
